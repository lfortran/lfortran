program allocatable_loop_02
    use iso_fortran_env, only: real64
    implicit none
    integer :: i, m, n_zero
    real(real64) :: ck, s
    real(real64), allocatable :: a(:), b(:), c(:), d(:), host_arr(:)

    ! 1. Constant small size inside a main-program loop (fits in stack slot)
    ck = 0.0_real64
    do i = 1, 100
        if (allocated(a)) error stop 1
        allocate(a(16))
        if (.not. allocated(a)) error stop 2
        a(1) = real(i, real64)
        ck = ck + a(1)
        deallocate(a)
    end do
    if (allocated(a)) error stop 3
    if (abs(ck - 5050.0_real64) > 1.0e-12_real64) error stop 4

    ! 2. Runtime size: both small (stack slot) and large (heap fallback)
    s = 0.0_real64
    do i = 1, 10
        if (mod(i, 2) == 0) then
            m = 16
        else
            m = 200
        end if
        allocate(b(m))
        if (size(b) /= m) error stop 5
        b = real(i, real64)
        if (mod(i, 3) == 0) then
            s = s + sum(b)
            deallocate(b)
            cycle
        end if
        s = s + sum(b)
        deallocate(b)
    end do
    if (allocated(b)) error stop 6
    if (abs(s - (1*200 + 2*16 + 3*200 + 4*16 + 5*200 + 6*16 + 7*200 + 8*16 + 9*200 + 10*16)) > 1.0e-9_real64) error stop 7

    ! 3. 0-trip loop must not allocate
    n_zero = 0
    do i = 1, n_zero
        allocate(c(16))
        c = 1.0_real64
        deallocate(c)
    end do
    if (allocated(c)) error stop 8

    ! 4. Early exit while allocated (exercises program-exit cleanup)
    do i = 1, 10
        allocate(d(16))
        d = real(i, real64)
        if (i == 4) exit
        deallocate(d)
    end do
    if (.not. allocated(d)) error stop 9
    if (abs(sum(d) - 64.0_real64) > 1.0e-12_real64) error stop 10

    ! 5. Host-associated allocatable used by a nested subroutine
    do i = 1, 5
        allocate(host_arr(8))
        call fill_host(real(i, real64))
        if (abs(sum(host_arr) - 8.0_real64 * real(i, real64)) > 1.0e-12_real64) error stop 11
        deallocate(host_arr)
    end do
    if (allocated(host_arr)) error stop 12

    print *, "ok"
contains
    subroutine fill_host(v)
        real(real64), intent(in) :: v
        host_arr = v
    end subroutine fill_host
end program allocatable_loop_02
