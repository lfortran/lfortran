! Each thread has its own copy of a variable of a derived type named in an
! OpenMP THREADPRIVATE directive, including the storage of its components.
module openmp_threadprivate_08_mod
    implicit none

    type :: inner
        integer, allocatable :: v(:)
        character(len=3) :: tag = 'new'
    end type inner

    type :: work
        integer :: n = 7
        real, allocatable :: x(:,:)
        integer, pointer :: p(:) => null()
        character(len=:), allocatable :: name
        character(len=2) :: codes(2) = 'cc'
        integer :: fixed(3) = [1, 2, 3]
        type(inner) :: part
    end type work

    type :: plain
        integer :: i = 5
        character(len=4) :: label = 'none'
    end type plain

    type(work) :: w
    type(work) :: warr(2)
    type(plain) :: pl
    type(plain) :: pinit = plain(9, 'nine')
    type(work), allocatable :: wa
    type(inner), allocatable :: ia(:)
    type(plain), pointer :: pp => null()
    !$omp threadprivate(w, warr, pl, pinit, wa, ia, pp)

contains

    subroutine check_initial(x, nbad)
        type(work), intent(in) :: x
        integer, intent(inout) :: nbad
        if (x%n /= 7 .or. any(x%fixed /= [1, 2, 3])) nbad = nbad + 1
        if (allocated(x%x) .or. allocated(x%name)) nbad = nbad + 1
        if (associated(x%p) .or. allocated(x%part%v)) nbad = nbad + 1
        if (any(x%codes /= 'cc') .or. x%part%tag /= 'new') nbad = nbad + 1
    end subroutine check_initial

    subroutine set(x, k)
        type(work), intent(inout) :: x
        integer, intent(in) :: k
        character(len=1) :: digit
        digit = achar(iachar('0') + k)
        x%n = k
        allocate(x%x(2, k + 1), x%p(k + 1), x%part%v(k + 1))
        x%x = k
        x%p = k
        x%part%v = k
        x%name = repeat(digit, k + 1)
        x%codes(1) = digit
        x%part%tag = digit
        x%fixed(2) = k
    end subroutine set

    subroutine check(x, k, nbad)
        type(work), intent(in) :: x
        integer, intent(in) :: k
        integer, intent(inout) :: nbad
        character(len=1) :: digit
        digit = achar(iachar('0') + k)
        if (x%n /= k .or. any(x%fixed /= [1, k, 3])) nbad = nbad + 1
        if (size(x%x, 2) /= k + 1 .or. any(x%x /= k)) nbad = nbad + 1
        if (size(x%p) /= k + 1 .or. any(x%p /= k)) nbad = nbad + 1
        if (size(x%part%v) /= k + 1 .or. any(x%part%v /= k)) nbad = nbad + 1
        if (len(x%name) /= k + 1 .or. x%name /= repeat(digit, k + 1)) nbad = nbad + 1
        if (x%codes(1) /= digit .or. x%codes(2) /= 'cc') nbad = nbad + 1
        if (x%part%tag /= digit) nbad = nbad + 1
    end subroutine check

    integer function saved(set_it, k) result(r)
        logical, intent(in) :: set_it
        integer, intent(in) :: k
        type(inner), save :: x
        !$omp threadprivate(x)
        if (set_it) then
            allocate(x%v(k + 1))
            x%v = k
        end if
        r = -1
        if (allocated(x%v)) r = sum(x%v)
    end function saved

end module openmp_threadprivate_08_mod

program openmp_threadprivate_08
    use omp_lib, only: omp_set_dynamic, omp_get_thread_num, omp_get_num_threads
    use openmp_threadprivate_08_mod
    implicit none
    integer :: me, nbad
    character(len=1) :: digit

    call omp_set_dynamic(.false.)
    nbad = 0
    !$omp parallel num_threads(4) private(me, digit) reduction(+:nbad)
    if (omp_get_num_threads() /= 4) nbad = nbad + 1
    me = omp_get_thread_num()
    digit = achar(iachar('0') + me)
    call check_initial(w, nbad)
    call check_initial(warr(1), nbad)
    call check_initial(warr(2), nbad)
    if (pl%i /= 5 .or. pl%label /= 'none') nbad = nbad + 1
    if (pinit%i /= 9 .or. pinit%label /= 'nine') nbad = nbad + 1
    if (allocated(wa) .or. allocated(ia) .or. associated(pp)) nbad = nbad + 1
    !$omp barrier
    call set(w, me)
    call set(warr(1), me + 1)
    call set(warr(2), me + 2)
    pl%i = me
    pl%label(me + 1:me + 1) = digit
    pinit%label = digit
    allocate(wa, ia(me + 1), pp)
    call check_initial(wa, nbad)
    call set(wa, me + 3)
    allocate(ia(me + 1)%v(me + 1))
    ia(me + 1)%v = me
    pp%i = me
    pp%label = digit
    !$omp barrier
    call check(w, me, nbad)
    call check(warr(1), me + 1, nbad)
    call check(warr(2), me + 2, nbad)
    !$omp end parallel
    print *, "set in a region", nbad
    if (nbad /= 0) error stop

    !$omp parallel num_threads(4) private(me, digit) reduction(+:nbad)
    me = omp_get_thread_num()
    digit = achar(iachar('0') + me)
    call check(w, me, nbad)
    call check(warr(1), me + 1, nbad)
    call check(warr(2), me + 2, nbad)
    call check(wa, me + 3, nbad)
    if (pl%i /= me .or. pl%label(me + 1:me + 1) /= digit) nbad = nbad + 1
    if (index(pl%label, 'n') /= merge(3, 1, me == 0)) nbad = nbad + 1
    if (pinit%i /= 9 .or. pinit%label /= digit) nbad = nbad + 1
    if (size(ia) /= me + 1 .or. sum(ia(me + 1)%v) /= me*(me + 1)) nbad = nbad + 1
    if (pp%i /= me .or. pp%label /= digit) nbad = nbad + 1
    !$omp barrier
    deallocate(w%x, w%name, wa)
    w%part%v = [me, me + 1]
    !$omp barrier
    if (allocated(w%x) .or. allocated(w%name) .or. allocated(wa)) nbad = nbad + 1
    if (size(w%part%v) /= 2 .or. w%part%v(2) /= me + 1) nbad = nbad + 1
    if (saved(.false., me) /= -1) nbad = nbad + 1
    !$omp barrier
    if (saved(.true., me) /= me*(me + 1)) nbad = nbad + 1
    !$omp barrier
    if (saved(.false., me) /= me*(me + 1)) nbad = nbad + 1
    !$omp end parallel
    print *, "used in a later region", nbad
    if (nbad /= 0) error stop
    print *, "ok"
end program openmp_threadprivate_08
