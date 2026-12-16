module openmp_private_allocatable_01_mod
    implicit none
contains
    subroutine alloc_and_fill(a, val)
        integer, allocatable, intent(inout) :: a(:)
        integer, intent(in) :: val
        if (.not. allocated(a)) allocate(a(4))
        a = val
    end subroutine alloc_and_fill

    subroutine add_offset(a, offset)
        integer, allocatable, intent(inout) :: a(:)
        integer, intent(in) :: offset
        a = a + offset
    end subroutine add_offset

    subroutine realloc_fill(a, n, val)
        integer, allocatable, intent(inout) :: a(:)
        integer, intent(in) :: n, val
        if (allocated(a)) deallocate(a)
        allocate(a(n))
        a = val
    end subroutine realloc_fill
end module openmp_private_allocatable_01_mod

program openmp_private_allocatable_01
    use omp_lib
    use openmp_private_allocatable_01_mod
    implicit none
    integer, allocatable :: work(:), unalloc(:), fp(:), fp_unalloc(:)
    integer :: tid, nbad

    ! 1. Allocated private array passed to allocatable intent(inout) dummy
    allocate(work(3))
    work = 5
    nbad = 0
    !$omp parallel private(work, tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    if (.not. allocated(work)) then
        nbad = nbad + 1
    else if (size(work) /= 3) then
        nbad = nbad + 1
    else
        call fill_local(work, tid + 10)
    end if
    !$omp barrier
    if (.not. allocated(work)) then
        nbad = nbad + 1
    else if (size(work) /= 3 .or. any(work /= tid + 10)) then
        nbad = nbad + 1
    end if
    !$omp end parallel
    if (nbad /= 0) error stop 1
    if (.not. allocated(work)) error stop 2
    if (size(work) /= 3 .or. any(work /= 5)) error stop 3

    ! 2. Unallocated private array allocated inside subroutine
    nbad = 0
    !$omp parallel private(unalloc, tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    if (allocated(unalloc)) nbad = nbad + 1
    call alloc_and_fill(unalloc, tid + 20)
    !$omp barrier
    if (.not. allocated(unalloc)) then
        nbad = nbad + 1
    else if (size(unalloc) /= 4 .or. any(unalloc /= tid + 20)) then
        nbad = nbad + 1
    end if
    !$omp end parallel
    if (nbad /= 0) error stop 4
    if (allocated(unalloc)) error stop 5

    ! 3. Allocated firstprivate array (non-1 lower bound) passed to allocatable dummy
    allocate(fp(-1:2))
    fp = [10, 20, 30, 40]
    nbad = 0
    !$omp parallel firstprivate(fp) private(tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    if (.not. allocated(fp)) then
        nbad = nbad + 1
    else if (lbound(fp, 1) /= -1 .or. ubound(fp, 1) /= 2) then
        nbad = nbad + 1
    else if (fp(-1) /= 10 .or. fp(0) /= 20 .or. fp(1) /= 30 .or. fp(2) /= 40) then
        nbad = nbad + 1
    else
        call add_offset(fp, tid + 1)
    end if
    !$omp barrier
    if (.not. allocated(fp)) then
        nbad = nbad + 1
    else if (fp(-1) /= 10 + tid + 1 .or. fp(2) /= 40 + tid + 1) then
        nbad = nbad + 1
    end if
    !$omp end parallel
    if (nbad /= 0) error stop 6
    if (.not. allocated(fp)) error stop 7
    if (lbound(fp, 1) /= -1 .or. ubound(fp, 1) /= 2) error stop 8
    if (any(fp /= [10, 20, 30, 40])) error stop 9

    ! 4. Unallocated firstprivate array allocated inside subroutine
    nbad = 0
    !$omp parallel firstprivate(fp_unalloc) private(tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    if (allocated(fp_unalloc)) nbad = nbad + 1
    call alloc_and_fill(fp_unalloc, tid + 30)
    !$omp barrier
    if (.not. allocated(fp_unalloc)) then
        nbad = nbad + 1
    else if (size(fp_unalloc) /= 4 .or. any(fp_unalloc /= tid + 30)) then
        nbad = nbad + 1
    end if
    !$omp end parallel
    if (nbad /= 0) error stop 10
    if (allocated(fp_unalloc)) error stop 11

    ! 5. Reallocating private array to a different size inside parallel region
    nbad = 0
    !$omp parallel private(work, tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    call realloc_fill(work, 5, tid + 100)
    !$omp barrier
    if (.not. allocated(work)) then
        nbad = nbad + 1
    else if (size(work) /= 5 .or. any(work /= tid + 100)) then
        nbad = nbad + 1
    end if
    !$omp end parallel
    if (nbad /= 0) error stop 12
    if (.not. allocated(work)) error stop 13
    if (size(work) /= 3 .or. any(work /= 5)) error stop 14

    ! 6. Nested parallel: shared(work) -> private(work)
    !$omp parallel shared(work)
    !$omp master
    !$omp parallel private(work)
    if (.not. allocated(work)) error stop 15
    if (size(work) /= 3) error stop 16
    work = 88
    if (any(work /= 88)) error stop 17
    !$omp end parallel
    !$omp end master
    !$omp end parallel
    if (.not. allocated(work)) error stop 18
    if (size(work) /= 3 .or. any(work /= 5)) error stop 19

    ! 7. Nested parallel: private(work) -> shared(work)
    !$omp parallel private(work)
    if (.not. allocated(work)) error stop 20
    work = 7
    !$omp parallel shared(work)
    !$omp master
    work = 11
    !$omp end master
    !$omp end parallel
    if (any(work /= 11)) error stop 21
    !$omp end parallel
    if (.not. allocated(work)) error stop 22
    if (size(work) /= 3 .or. any(work /= 5)) error stop 23

    ! 8. Nested parallel shared(work) inside task private(work)
    !$omp parallel
    !$omp single
    !$omp task private(work)
    if (.not. allocated(work)) error stop 24
    work = 13
    !$omp parallel shared(work)
    !$omp master
    work = 42
    !$omp end master
    !$omp end parallel
    if (any(work /= 42)) error stop 25
    !$omp end task
    !$omp end single
    !$omp end parallel
    if (.not. allocated(work)) error stop 26
    if (size(work) /= 3 .or. any(work /= 5)) error stop 27

    print *, "ok"
contains
    subroutine fill_local(a, val)
        integer, allocatable, intent(inout) :: a(:)
        integer, intent(in) :: val
        a = val
    end subroutine fill_local
end program openmp_private_allocatable_01
