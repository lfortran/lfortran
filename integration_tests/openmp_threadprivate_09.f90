! Threadprivate allocatable, pointer, character and derived type variables of
! a module that is compiled on its own: every object file uses the same copy
! of a thread, whichever of them the thread uses it in first.
subroutine set_all(k)
    use openmp_threadprivate_09_mod
    implicit none
    integer, intent(in) :: k
    character(len=1) :: digit
    digit = achar(iachar('0') + k)
    allocate(a(2, k + 1), p(k + 1), w%v(k + 1), warr(2)%v(k + 1))
    a = k
    p = k
    s = digit
    sa(2) = digit
    d = repeat(digit, k + 1)
    w%v = k
    w%tag = digit
    warr(2)%v = k
end subroutine set_all

program openmp_threadprivate_09
    use omp_lib, only: omp_set_dynamic, omp_get_thread_num, omp_get_num_threads
    use openmp_threadprivate_09_mod
    implicit none
    integer :: me, nbad
    interface
        subroutine set_all(k)
            integer, intent(in) :: k
        end subroutine set_all
    end interface

    call omp_set_dynamic(.false.)
    nbad = 0
    !$omp parallel num_threads(4) private(me) reduction(+:nbad)
    if (omp_get_num_threads() /= 4) nbad = nbad + 1
    me = omp_get_thread_num()
    if (allocated(a) .or. associated(p) .or. allocated(d)) nbad = nbad + 1
    if (s /= 'abc' .or. any(sa /= 'xy')) nbad = nbad + 1
    if (allocated(w%v) .or. w%tag /= 'new' .or. allocated(warr(2)%v)) nbad = nbad + 1
    !$omp barrier
    call set_all(me)
    !$omp barrier
    call check(me, nbad)
    if (any(a /= me) .or. any(p /= me) .or. len(d) /= me + 1) nbad = nbad + 1
    !$omp end parallel
    print *, "set in a region", nbad
    if (nbad /= 0) error stop

    !$omp parallel num_threads(4) private(me) reduction(+:nbad)
    me = omp_get_thread_num()
    call check(me, nbad)
    !$omp barrier
    deallocate(a, w%v)
    !$omp barrier
    if (allocated(a) .or. allocated(w%v)) nbad = nbad + 1
    if (sum(warr(2)%v) /= me*(me + 1)) nbad = nbad + 1
    !$omp end parallel
    print *, "used in a later region", nbad
    if (nbad /= 0) error stop
    print *, "ok"
end program openmp_threadprivate_09
