module openmp_atomic_01_mod
    implicit none

    type :: counter_t
        integer :: count = 0
        real(8) :: total = 0.0d0
        logical :: done = .false.
    end type counter_t

contains

    subroutine orphaned_atomic_write_read(x, y)
        integer, intent(inout) :: x
        integer, intent(out) :: y
!$omp atomic write
        x = 77
!$omp atomic read
        y = x
    end subroutine orphaned_atomic_write_read

    subroutine orphaned_atomic_inc(x)
        integer, intent(inout) :: x
!$omp atomic update
        x = x + 1
    end subroutine orphaned_atomic_inc

    subroutine orphaned_atomic_capture_inc(x, old_val)
        integer, intent(inout) :: x
        integer, intent(out) :: old_val
!$omp atomic capture
        old_val = x
        x = x + 1
!$omp end atomic
    end subroutine orphaned_atomic_capture_inc

end module openmp_atomic_01_mod

program openmp_atomic_01
    use openmp_atomic_01_mod
    implicit none

    integer :: x, y, i, s, c, old_val, new_val
    real(8) :: rx, ry, rs
    logical :: lx, ly
    integer :: arr(4), seen(100), seen2(100)
    type(counter_t) :: box

    ! 1. Basic integer atomic write and read inside parallel (no end atomic)
    x = 0
    y = 0
!$omp parallel shared(x, y)
!$omp atomic write
    x = 42
!$omp barrier
!$omp atomic read
    y = x
!$omp end parallel
    if (y /= 42) error stop

    ! 2. Real(8) and logical atomic write/read with explicit end atomic,
    !    uppercase directives, memory-order clauses, commas, and hint
    rx = 0.0d0
    ry = 0.0d0
    lx = .false.
    ly = .false.
!$omp parallel shared(rx, ry, lx, ly)
!$OMP ATOMIC WRITE, RELEASE
    rx = 3.5d0
!$OMP END ATOMIC
!$omp atomic seq_cst write
    lx = .true.
!$omp endatomic
!$omp barrier
!$OMP ATOMIC READ, ACQUIRE
    ry = rx
!$omp atomic relaxed, read hint(0)
    ly = lx
!$omp end parallel
    if (abs(ry - 3.5d0) > 1.0d-12) error stop
    if (.not. ly) error stop

    ! 3. Atomic update (explicit and bare) on integer and real(8)
    s = 0
    rs = 0.0d0
!$omp parallel do shared(s, rs)
    do i = 1, 100
!$omp atomic update
        s = s + i
!$omp atomic acq_rel update
        rs = rs + 0.5d0
!$omp end atomic
    end do
!$omp end parallel do
    if (s /= 5050) error stop
    if (abs(rs - 50.0d0) > 1.0d-12) error stop

    ! 4. Atomic capture (both pre-capture and post-capture two-statement forms)
    c = 0
    seen = 0
!$omp parallel do shared(c, seen) private(old_val)
    do i = 1, 100
!$omp atomic capture
        old_val = c
        c = c + 1
!$omp end atomic
        seen(old_val + 1) = 1
    end do
!$omp end parallel do
    if (c /= 100) error stop
    if (sum(seen) /= 100) error stop

    c = 0
    seen2 = 0
!$omp parallel do shared(c, seen2) private(new_val)
    do i = 1, 100
!$omp atomic capture seq_cst
        c = c + 1
        new_val = c
!$omp end atomic
        seen2(new_val) = 1
    end do
!$omp end parallel do
    if (c /= 100) error stop
    if (sum(seen2) /= 100) error stop

    ! 5. Derived-type components and array elements
    box%count = 0
    box%total = 0.0d0
    box%done = .false.
    arr = 0
!$omp parallel do shared(box, arr)
    do i = 1, 100
!$omp atomic update
        box%count = box%count + 1
!$omp atomic update
        box%total = box%total + 0.25d0
!$omp atomic update
        arr(mod(i - 1, 4) + 1) = arr(mod(i - 1, 4) + 1) + 1
    end do
!$omp end parallel do
    if (box%count /= 100) error stop
    if (abs(box%total - 25.0d0) > 1.0d-12) error stop
    if (any(arr /= 25)) error stop

!$omp parallel shared(box, ly)
!$omp atomic write
    box%done = .true.
!$omp barrier
!$omp atomic read
    ly = box%done
!$omp end parallel
    if (.not. ly) error stop

    ! 6. Orphaned atomic constructs: standalone and called from parallel region
    x = 0
    y = 0
    call orphaned_atomic_write_read(x, y)
    if (x /= 77 .or. y /= 77) error stop

    call orphaned_atomic_inc(x)
    if (x /= 78) error stop

    c = 0
    seen = 0
!$omp parallel do shared(c, seen) private(old_val)
    do i = 1, 100
        call orphaned_atomic_capture_inc(c, old_val)
        seen(old_val + 1) = 1
    end do
!$omp end parallel do
    if (c /= 100) error stop
    if (sum(seen) /= 100) error stop

    x = 0
!$omp parallel do shared(x)
    do i = 1, 100
        call orphaned_atomic_inc(x)
    end do
!$omp end parallel do
    if (x /= 100) error stop

    ! 7. Standalone atomic outside any parallel region in main program
    x = 0
!$omp atomic write
    x = 123
!$omp atomic read
    y = x
    if (y /= 123) error stop

    print *, "ok"
end program openmp_atomic_01
