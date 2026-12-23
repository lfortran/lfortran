! Each thread has its own copy of a threadprivate allocatable or pointer array,
! whether declared in a module or as a saved local variable of a procedure.
module openmp_threadprivate_05_mod
    implicit none
    integer, allocatable :: mod_arr(:)
    integer, allocatable :: mod_assigned(:)
    integer, pointer :: mod_ptr(:) => null()
    character(len=:), allocatable :: mod_str(:)
    !$omp threadprivate(mod_arr, mod_assigned, mod_ptr, mod_str)

contains

    function make_arr(n, val) result(r)
        integer, intent(in) :: n, val
        integer, allocatable :: r(:)
        allocate(r(n))
        r = val
    end function make_arr

    subroutine alloc_dummy(x, n, val)
        integer, allocatable, intent(inout) :: x(:)
        integer, intent(in) :: n, val
        if (allocated(x)) deallocate(x)
        allocate(x(n))
        x = val
    end subroutine alloc_dummy

    subroutine check_saved_alloc(me, do_free, n, s)
        integer, intent(in) :: me
        logical, intent(in) :: do_free
        integer, intent(out) :: n, s
        integer, allocatable, save :: local_arr(:)
        !$omp threadprivate(local_arr)
        if (do_free) then
            if (allocated(local_arr)) deallocate(local_arr)
            n = 0
            s = 0
            return
        end if
        if (.not. allocated(local_arr)) then
            allocate(local_arr(me + 1))
            local_arr = 100 + me
        end if
        n = size(local_arr)
        s = sum(local_arr)
    end subroutine check_saved_alloc

end module openmp_threadprivate_05_mod

program openmp_threadprivate_05
    use omp_lib, only: omp_get_thread_num, omp_set_dynamic
    use openmp_threadprivate_05_mod, only: mod_arr, mod_assigned, mod_ptr, &
        mod_str, make_arr, alloc_dummy, check_saved_alloc
    implicit none
    integer :: tid, n, s, nbad
    integer, target :: tgt(4)

    call omp_set_dynamic(.false.)
    tgt = [10, 20, 30, 40]
    nbad = 0

    ! 1. Module threadprivate allocatable array: deterministic staged allocation
    !    and independent sizing/values per thread.
    !$omp parallel num_threads(4) private(tid, n, s) reduction(+:nbad)
    tid = omp_get_thread_num()

    if (allocated(mod_arr)) nbad = nbad + 1
    if (tid == 0) then
        allocate(mod_arr(1))
        mod_arr = 10
    end if
    !$omp barrier
    if (tid > 0) then
        allocate(mod_arr(tid + 1))
        mod_arr = 10 * (tid + 1)
    end if
    !$omp barrier
    if (size(mod_arr) /= tid + 1) then
        nbad = nbad + 1
    else if (any(mod_arr /= 10 * (tid + 1))) then
        nbad = nbad + 1
    end if
    !$omp barrier
    deallocate(mod_arr)
    if (allocated(mod_arr)) nbad = nbad + 1

    ! 2. Passing threadprivate allocatable array to an allocatable dummy.
    call alloc_dummy(mod_arr, tid + 2, 200 + tid)
    !$omp barrier
    if (size(mod_arr) /= tid + 2) then
        nbad = nbad + 1
    else if (any(mod_arr /= 200 + tid)) then
        nbad = nbad + 1
    end if
    !$omp barrier
    deallocate(mod_arr)

    ! 3. Module threadprivate pointer array.
    if (associated(mod_ptr)) nbad = nbad + 1
    mod_ptr => tgt(1:tid + 1)
    !$omp barrier
    if (.not. associated(mod_ptr)) then
        nbad = nbad + 1
    else if (size(mod_ptr) /= tid + 1) then
        nbad = nbad + 1
    else if (mod_ptr(tid + 1) /= 10 * (tid + 1)) then
        nbad = nbad + 1
    end if
    !$omp barrier
    nullify(mod_ptr)
    if (associated(mod_ptr)) nbad = nbad + 1

    ! 4. Module threadprivate deferred-length character allocatable array.
    if (allocated(mod_str)) nbad = nbad + 1
    allocate(character(len=2) :: mod_str(tid + 1))
    mod_str = char(ichar('a') + tid) // char(ichar('0') + tid)
    !$omp barrier
    if (size(mod_str) /= tid + 1) then
        nbad = nbad + 1
    else if (mod_str(1) /= char(ichar('a') + tid) // char(ichar('0') + tid)) then
        nbad = nbad + 1
    end if
    !$omp barrier
    deallocate(mod_str)

    ! 5. Whole-array move assignment as first access to a threadprivate allocatable.
    mod_assigned = make_arr(tid + 1, 300 + tid)
    !$omp barrier
    if (size(mod_assigned) /= tid + 1) then
        nbad = nbad + 1
    else if (any(mod_assigned /= 300 + tid)) then
        nbad = nbad + 1
    end if
    !$omp barrier
    deallocate(mod_assigned)

    ! 6. Saved local threadprivate allocatable array inside a procedure.
    call check_saved_alloc(tid, .false., n, s)
    !$omp barrier
    if (n /= tid + 1 .or. s /= (tid + 1) * (100 + tid)) nbad = nbad + 1
    !$omp end parallel

    if (nbad /= 0) error stop 1

    ! Saved local threadprivate allocatable persists per thread across regions.
    !$omp parallel num_threads(4) private(tid, n, s) reduction(+:nbad)
    tid = omp_get_thread_num()
    call check_saved_alloc(tid, .false., n, s)
    if (n /= tid + 1 .or. s /= (tid + 1) * (100 + tid)) nbad = nbad + 1
    call check_saved_alloc(tid, .true., n, s)
    !$omp end parallel

    if (nbad /= 0) error stop 2
    print *, "ok"
end program openmp_threadprivate_05
