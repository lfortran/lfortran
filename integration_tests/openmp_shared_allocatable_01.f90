module openmp_shared_allocatable_01_mod
    implicit none
    type :: pair_t
        integer :: x
        integer :: y
    end type pair_t
    type :: data
        integer :: v
    end type data
    type :: tdata
        integer :: v
    end type tdata
contains
    subroutine alloc_and_fill(a, val)
        integer, allocatable, intent(inout) :: a(:)
        integer, intent(in) :: val
        if (.not. allocated(a)) allocate(a(4))
        a = val
    end subroutine alloc_and_fill

    subroutine check_in(a, expected, ok)
        integer, allocatable, intent(in) :: a(:)
        integer, intent(in) :: expected
        logical, intent(out) :: ok
        ok = allocated(a)
        if (ok) ok = (size(a) == 4 .and. all(a == expected))
    end subroutine check_in

    subroutine realloc_inside_parallel(a)
        integer, allocatable, intent(inout) :: a(:)
        !$omp parallel shared(a)
        !$omp single
        if (allocated(a)) deallocate(a)
        allocate(a(5))
        a = 99
        !$omp end single
        !$omp end parallel
    end subroutine realloc_inside_parallel

    subroutine alloc_scalar(s, val)
        integer, allocatable, intent(inout) :: s
        integer, intent(in) :: val
        if (.not. allocated(s)) allocate(s)
        s = val
    end subroutine alloc_scalar

    subroutine alloc_pairs(p)
        type(pair_t), allocatable, intent(inout) :: p(:)
        if (.not. allocated(p)) allocate(p(3))
        p%x = 7
        p%y = 11
    end subroutine alloc_pairs
end module openmp_shared_allocatable_01_mod

program openmp_shared_allocatable_01
    use openmp_shared_allocatable_01_mod
    implicit none
    integer, allocatable :: work(:), unalloc(:), s
    type(pair_t), allocatable :: pairs(:)
    type(data), allocatable :: d_arr(:)
    type(tdata), allocatable :: td_arr(:)
    class(*), allocatable :: poly, poly_out
    integer :: nbad, host_counter
    logical :: ok

    ! 1. Allocated shared array passed to allocatable intent(inout) dummy
    allocate(work(3))
    work = 5
    !$omp parallel shared(work)
    !$omp critical
    call fill_local(work)
    !$omp end critical
    !$omp end parallel
    if (.not. allocated(work)) error stop 1
    if (size(work) /= 3 .or. any(work /= 2)) error stop 2

    ! 2. Unallocated shared array allocated inside parallel master via module sub
    !$omp parallel shared(unalloc)
    !$omp master
    call alloc_and_fill(unalloc, 42)
    !$omp end master
    !$omp end parallel
    if (.not. allocated(unalloc)) error stop 3
    if (size(unalloc) /= 4 .or. any(unalloc /= 42)) error stop 4

    ! 3. Allocated shared array passed to allocatable intent(in) dummy
    nbad = 0
    !$omp parallel shared(unalloc) private(ok) reduction(+:nbad)
    call check_in(unalloc, 42, ok)
    if (.not. ok) nbad = nbad + 1
    !$omp end parallel
    if (nbad /= 0) error stop 5

    ! 4. Allocatable dummy argument reallocated inside parallel region
    call realloc_inside_parallel(unalloc)
    if (.not. allocated(unalloc)) error stop 6
    if (size(unalloc) /= 5 .or. any(unalloc /= 99)) error stop 7

    ! 5. Unallocated shared allocatable scalar allocated inside parallel master
    !$omp parallel shared(s)
    !$omp master
    call alloc_scalar(s, 123)
    !$omp end master
    !$omp end parallel
    if (.not. allocated(s)) error stop 8
    if (s /= 123) error stop 9

    ! 6. Shared allocatable array of module-defined derived type
    !$omp parallel shared(pairs)
    !$omp master
    call alloc_pairs(pairs)
    !$omp end master
    !$omp end parallel
    if (.not. allocated(pairs)) error stop 10
    if (size(pairs) /= 3 .or. any(pairs%x /= 7) .or. any(pairs%y /= 11)) error stop 11

    ! 7. Parallel region inside an if branch and nested parallel sharing an allocatable
    deallocate(unalloc)
    if (.not. allocated(unalloc)) then
        !$omp parallel shared(unalloc)
        !$omp master
        !$omp parallel shared(unalloc)
        !$omp master
        call alloc_and_fill(unalloc, 77)
        !$omp end master
        !$omp end parallel
        !$omp end master
        !$omp end parallel
    end if
    if (.not. allocated(unalloc)) error stop 12
    if (size(unalloc) /= 4 .or. any(unalloc /= 77)) error stop 13

    ! 8. Internal procedure referencing a host variable in the same TU, and
    !    internal procedure containing a parallel region sharing a host allocatable
    host_counter = 0
    call bump_host_counter()
    if (host_counter /= 1) error stop 14
    call update_host_alloc()
    if (.not. allocated(work)) error stop 15
    if (size(work) /= 3 .or. any(work /= 33)) error stop 16

    ! 9. Unlimited polymorphic allocatable shared in parallel region
    allocate(poly, source=42)
    !$omp parallel shared(poly, poly_out)
    !$omp master
    if (.not. allocated(poly)) error stop 17
    allocate(poly_out, source=99)
    !$omp end master
    !$omp end parallel
    if (.not. allocated(poly_out)) error stop 18
    select type (poly_out)
    type is (integer)
        if (poly_out /= 99) error stop 19
    class default
        error stop 20
    end select

    ! 10. Shared allocatable of module-defined derived types named data / tdata
    !$omp parallel shared(d_arr, td_arr)
    !$omp master
    allocate(d_arr(2), td_arr(2))
    d_arr%v = 13
    td_arr%v = 17
    !$omp end master
    !$omp end parallel
    if (.not. allocated(d_arr) .or. .not. allocated(td_arr)) error stop 21
    if (size(d_arr) /= 2 .or. any(d_arr%v /= 13)) error stop 22
    if (size(td_arr) /= 2 .or. any(td_arr%v /= 17)) error stop 23

    ! 11. Parallel region with shared allocatable inside an ASSOCIATE block
    call test_associate_omp(3)

    print *, "ok"
contains
    subroutine test_associate_omp(n)
        integer, intent(in) :: n
        integer, allocatable :: arr(:)
        integer :: bad
        associate (k => n)
            allocate(arr(k))
            arr = [10, 20, 30]
            bad = 0
            !$omp parallel default(none) shared(arr) reduction(+:bad)
            if (arr(1) /= 10 .or. arr(2) /= 20 .or. arr(3) /= 30) bad = bad + 1
            !$omp end parallel
            if (bad /= 0) error stop 24
        end associate
    end subroutine test_associate_omp

    subroutine fill_local(a)
        integer, allocatable, intent(inout) :: a(:)
        a = 2
    end subroutine fill_local

    subroutine bump_host_counter()
        host_counter = host_counter + 1
    end subroutine bump_host_counter

    subroutine update_host_alloc()
        !$omp parallel shared(work)
        !$omp master
        work = 33
        !$omp end master
        !$omp end parallel
    end subroutine update_host_alloc
end program openmp_shared_allocatable_01
