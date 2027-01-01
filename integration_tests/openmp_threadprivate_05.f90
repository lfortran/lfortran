! Each thread has its own copy of an allocatable array named in an OpenMP
! THREADPRIVATE directive: its allocation status, bounds and values.
module openmp_threadprivate_05_mod
    implicit none
    integer, parameter :: dp = kind(0.d0)
    integer, allocatable :: a(:)
    real(dp), allocatable, save :: b(:,:)
    complex(dp), allocatable :: c(:,:,:)
    real, allocatable :: d(:,:,:,:)
    !$omp threadprivate(a, b, c, d)

contains

    subroutine fill_out(x, n, v)
        real(dp), allocatable, intent(out) :: x(:,:)
        integer, intent(in) :: n, v
        if (allocated(x)) error stop
        allocate(x(0:n, 2))
        x = v
    end subroutine fill_out

    subroutine grow(x)
        integer, allocatable, intent(inout) :: x(:)
        x = [x, x(1)]
    end subroutine grow

    ! The bounds of a local array depend on a threadprivate array.
    integer function sum_copy() result(r)
        integer :: copy(size(a))
        copy = a
        r = sum(copy)
    end function sum_copy

    ! A saved local, used as a cache of the thread.
    integer function cached(me) result(n)
        integer, intent(in) :: me
        integer, allocatable, save :: cache(:)
        real(dp), allocatable, save :: work(:,:)
        !$omp threadprivate(cache, work)
        if (.not. allocated(cache)) then
            allocate(cache(me + 1), work(2, me + 1))
            cache = me
            work = me
        end if
        n = 100*size(cache) + cache(me + 1) + nint(sum(work)) - 2*me*(me + 1)
    end function cached

    ! A saved local used in a region of its own procedure.
    subroutine local_region(tot)
        integer, intent(out) :: tot
        integer, allocatable, save :: w(:)
        integer, save :: k
        !$omp threadprivate(w, k)
        tot = 0
        !$omp parallel num_threads(4) reduction(+:tot)
        if (allocated(w)) deallocate(w)
        allocate(w(3))
        k = 1
        !$omp barrier
        w = tid() + 1
        k = w(1)
        !$omp barrier
        tot = tot + sum(w) + k
        !$omp end parallel
    end subroutine local_region

    integer function tid()
        use omp_lib, only: omp_get_thread_num
        tid = omp_get_thread_num()
    end function tid

end module openmp_threadprivate_05_mod

program openmp_threadprivate_05
    use omp_lib, only: omp_set_dynamic, omp_get_num_threads
    use openmp_threadprivate_05_mod
    implicit none
    integer :: me, nbad, tot, i
    integer, allocatable :: t(:)

    call omp_set_dynamic(.false.)
    nbad = 0
    !$omp parallel num_threads(4) private(me) reduction(+:nbad)
    if (omp_get_num_threads() /= 4) nbad = nbad + 1
    me = tid()
    if (allocated(a) .or. allocated(b) .or. allocated(c) .or. allocated(d)) nbad = nbad + 1
    !$omp barrier
    allocate(a(me + 1), b(2, me + 1), c(2, 2, -me:0), d(1, 2, 3, me + 1))
    a = me
    b = 10 + me
    c = cmplx(me, -me, dp)
    d = 20 + me
    !$omp barrier
    if (size(a) /= me + 1) nbad = nbad + 1
    if (any(a /= me)) nbad = nbad + 1
    if (any(shape(b) /= [2, me + 1])) nbad = nbad + 1
    if (any(b /= 10 + me)) nbad = nbad + 1
    if (lbound(c, 3) /= -me .or. any(c /= cmplx(me, -me, dp))) nbad = nbad + 1
    if (size(d) /= 6*(me + 1) .or. any(d /= 20 + me)) nbad = nbad + 1
    !$omp end parallel
    print *, "allocated in a region", nbad
    if (nbad /= 0) error stop

    ! The copies persist between regions.
    !$omp parallel num_threads(4) private(me, i) reduction(+:nbad)
    me = tid()
    if (size(a) /= me + 1 .or. any(a /= me)) nbad = nbad + 1
    if (any(b /= 10 + me) .or. size(d, 4) /= me + 1) nbad = nbad + 1
    if (sum_copy() /= me*(me + 1)) nbad = nbad + 1
    !$omp barrier
    call grow(a)
    call fill_out(b, me, 30 + me)
    !$omp barrier
    if (size(a) /= me + 2 .or. any(a /= me)) nbad = nbad + 1
    if (lbound(b, 1) /= 0 .or. ubound(b, 1) /= me) nbad = nbad + 1
    if (any(b /= 30 + me)) nbad = nbad + 1
    a = [(me + i, i = 1, 2*me + 1)]
    !$omp barrier
    if (size(a) /= 2*me + 1 .or. a(1) /= me + 1) nbad = nbad + 1
    deallocate(b)
    !$omp barrier
    if (allocated(b)) nbad = nbad + 1
    if (.not. allocated(a)) nbad = nbad + 1
    !$omp end parallel
    print *, "used in a later region", nbad
    if (nbad /= 0) error stop

    !$omp parallel num_threads(4) private(me, t) reduction(+:nbad)
    me = tid()
    call move_alloc(a, t)
    !$omp barrier
    if (allocated(a) .or. size(t) /= 2*me + 1) nbad = nbad + 1
    t = 50 + me
    call move_alloc(t, a)
    !$omp barrier
    if (size(a) /= 2*me + 1 .or. any(a /= 50 + me)) nbad = nbad + 1
    ! Only some of the threads have the array allocated.
    if (mod(me, 2) == 0) deallocate(a)
    !$omp barrier
    if (allocated(a) .neqv. mod(me, 2) == 1) nbad = nbad + 1
    !$omp end parallel
    print *, "move_alloc and deallocate", nbad
    if (nbad /= 0) error stop
    if (allocated(a) .or. size(d) /= 6 .or. any(d /= 20)) error stop

    do i = 1, 2
        !$omp parallel num_threads(4) private(me) reduction(+:nbad)
        me = tid()
        if (cached(me) /= 100*(me + 1) + me) nbad = nbad + 1
        !$omp barrier
        if (cached(me) /= 100*(me + 1) + me) nbad = nbad + 1
        !$omp end parallel
        call local_region(tot)
        if (tot /= 40) nbad = nbad + 1
    end do
    print *, "saved locals", nbad
    if (nbad /= 0) error stop
    print *, "ok"
end program openmp_threadprivate_05
