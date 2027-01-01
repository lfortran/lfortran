! Each thread has its own copy of a pointer named in an OpenMP THREADPRIVATE
! directive: its association status, bounds and target.
module openmp_threadprivate_06_mod
    implicit none
    integer, pointer :: p(:) => null()
    real, pointer :: q(:,:)
    integer, pointer :: s => null()
    integer, target :: common_target = 5
    integer, pointer :: r => common_target
    !$omp threadprivate(p, q, s, r)

contains

    subroutine associate_dummy(x, t)
        integer, pointer, intent(inout) :: x(:)
        integer, target, intent(in) :: t(:)
        x => t
    end subroutine associate_dummy

    subroutine allocate_dummy(x, y, n)
        real, pointer, intent(out) :: x(:,:)
        integer, pointer, intent(out) :: y
        integer, intent(in) :: n
        allocate(x(n, 2), y)
        x = n
        y = n
    end subroutine allocate_dummy

    function every_second(t) result(x)
        integer, target, intent(in) :: t(:)
        integer, pointer :: x(:)
        x => t(::2)
    end function every_second

    integer function saved_pointer(set, t) result(v)
        logical, intent(in) :: set
        integer, target, intent(in) :: t(:)
        integer, pointer, save :: x(:) => null()
        !$omp threadprivate(x)
        if (set) x => t
        v = -1
        if (associated(x)) v = sum(x)
    end function saved_pointer

end module openmp_threadprivate_06_mod

program openmp_threadprivate_06
    use omp_lib, only: omp_set_dynamic, omp_get_thread_num, omp_get_num_threads
    use openmp_threadprivate_06_mod
    implicit none
    integer, target :: t(6, 0:3)
    integer :: me, nbad, i, j

    call omp_set_dynamic(.false.)
    do j = 0, 3
        do i = 1, 6
            t(i, j) = 10*j + i
        end do
    end do
    nbad = 0
    !$omp parallel num_threads(4) private(me) reduction(+:nbad)
    if (omp_get_num_threads() /= 4) nbad = nbad + 1
    me = omp_get_thread_num()
    if (associated(p) .or. associated(s)) nbad = nbad + 1
    if (.not. associated(r, common_target)) nbad = nbad + 1
    !$omp barrier
    p => t(:, me)
    s => t(me + 1, me)
    r => t(2, me)
    call allocate_dummy(q, s, me + 1)
    !$omp barrier
    if (size(p) /= 6) nbad = nbad + 1
    if (any(p /= t(:, me))) nbad = nbad + 1
    if (r /= 10*me + 2) nbad = nbad + 1
    if (size(q, 1) /= me + 1 .or. any(q /= me + 1)) nbad = nbad + 1
    if (s /= me + 1) nbad = nbad + 1
    !$omp end parallel
    print *, "associated in a region", nbad
    if (nbad /= 0) error stop

    !$omp parallel num_threads(4) private(me) reduction(+:nbad)
    me = omp_get_thread_num()
    if (any(p /= t(:, me)) .or. any(q /= me + 1) .or. s /= me + 1) nbad = nbad + 1
    !$omp barrier
    deallocate(q, s)
    nullify(s)
    p(1) = -me
    p => every_second(t(:, me))
    !$omp barrier
    if (size(p) /= 3 .or. p(1) /= -me .or. p(3) /= 10*me + 5) nbad = nbad + 1
    call associate_dummy(p, t(5 - me:, me))
    !$omp barrier
    if (size(p) /= me + 2 .or. p(1) /= 10*me + 5 - me) nbad = nbad + 1
    if (mod(me, 2) == 0) nullify(p)
    !$omp barrier
    if (associated(p) .neqv. mod(me, 2) == 1) nbad = nbad + 1
    if (associated(s)) nbad = nbad + 1
    if (saved_pointer(.false., t(:, me)) /= -1) nbad = nbad + 1
    !$omp barrier
    if (saved_pointer(.true., t(2:3, me)) /= 20*me + 5) nbad = nbad + 1
    !$omp barrier
    if (saved_pointer(.false., t(:, me)) /= 20*me + 5) nbad = nbad + 1
    !$omp end parallel
    print *, "used in a later region", nbad
    if (nbad /= 0) error stop
    if (associated(p) .or. r /= 2) error stop
    print *, "ok"
end program openmp_threadprivate_06
