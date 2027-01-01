! Each thread has its own copy of a character variable named in an OpenMP
! THREADPRIVATE directive: a scalar or an array, of a fixed or a deferred
! length.
module openmp_threadprivate_07_mod
    implicit none
    character(len=4) :: s = 'abcd'
    character(len=3) :: blank
    character(len=2) :: arr(3) = ['ab', 'cd', 'ef']
    character(len=:), allocatable :: d
    character(len=:), allocatable :: da(:)
    character(len=3), allocatable :: fa(:)
    character(len=2), pointer :: pa(:) => null()
    character(len=4) :: ns = 'init'
    integer, allocatable :: na(:)
    !$omp threadprivate(s, blank, arr, d, da, fa, pa, ns, na)
    namelist /group/ ns, na

contains

    subroutine set_all(me)
        integer, intent(in) :: me
        character(len=1) :: digit
        digit = achar(iachar('0') + me)
        s(me + 1:me + 1) = digit
        blank = digit
        arr(2) = digit // digit
        d = repeat(digit, me + 1)
        allocate(character(len=me + 1) :: da(2))
        da = digit
        allocate(fa(me + 1))
        fa = digit // 'x'
        allocate(pa(me + 1))
        pa = 'p' // digit
    end subroutine set_all

    subroutine check_all(me, nbad)
        integer, intent(in) :: me
        integer, intent(inout) :: nbad
        character(len=1) :: digit
        character(len=4) :: expected
        digit = achar(iachar('0') + me)
        expected = 'abcd'
        expected(me + 1:me + 1) = digit
        if (s /= expected) nbad = nbad + 1
        if (blank /= digit // '  ') nbad = nbad + 1
        if (arr(1) /= 'ab' .or. arr(2) /= digit // digit .or. arr(3) /= 'ef') nbad = nbad + 1
        if (.not. allocated(d)) then
            nbad = nbad + 1
        else
            if (len(d) /= me + 1 .or. d /= repeat(digit, me + 1)) nbad = nbad + 1
        end if
        if (len(da) /= me + 1 .or. size(da) /= 2 .or. any(da /= digit)) nbad = nbad + 1
        if (size(fa) /= me + 1 .or. any(fa /= digit // 'x ')) nbad = nbad + 1
        if (size(pa) /= me + 1 .or. any(pa /= 'p' // digit)) nbad = nbad + 1
    end subroutine check_all

    ! These use the variables only through the namelist.
    logical function group_contains(text)
        character(len=*), intent(in) :: text
        character(len=80) :: buffer(8)
        integer :: i
        write(buffer, nml=group)
        group_contains = .false.
        do i = 1, size(buffer)
            if (index(buffer(i), text) > 0) group_contains = .true.
        end do
    end function group_contains

    subroutine read_group(buffer)
        character(len=*), intent(in) :: buffer
        read(buffer, nml=group)
    end subroutine read_group

    subroutine check_namelist(me, nbad)
        integer, intent(in) :: me
        integer, intent(inout) :: nbad
        character(len=80) :: input
        character(len=1) :: digit
        digit = achar(iachar('0') + me)
        allocate(na(1))
        na = 0
        if (.not. group_contains('init')) nbad = nbad + 1
        input = "&group ns='n" // digit // "', na=" // digit // " /"
        !$omp barrier
        call read_group(input)
        !$omp barrier
        if (ns /= 'n' // digit .or. na(1) /= me) nbad = nbad + 1
    end subroutine check_namelist

    subroutine append(x, c)
        character(len=*), intent(inout) :: x
        character(len=1), intent(in) :: c
        x(len_trim(x) + 1:) = c
    end subroutine append

    subroutine saved(first, c)
        logical, intent(in) :: first
        character(len=5), intent(inout) :: c
        character(len=5), save :: x = 'hello'
        character(len=5), save :: y(2) = 'world'
        !$omp threadprivate(x, y)
        if (first) then
            if (x /= 'hello' .or. any(y /= 'world')) error stop
            x = c
            y(2) = c
        else
            if (y(1) /= 'world' .or. x /= y(2)) error stop
            c = x
        end if
    end subroutine saved

end module openmp_threadprivate_07_mod

program openmp_threadprivate_07
    use omp_lib, only: omp_set_dynamic, omp_get_thread_num, omp_get_num_threads
    use openmp_threadprivate_07_mod
    implicit none
    integer :: me, nbad
    character(len=5) :: c

    call omp_set_dynamic(.false.)
    nbad = 0
    !$omp parallel num_threads(4) private(me) reduction(+:nbad)
    if (omp_get_num_threads() /= 4) nbad = nbad + 1
    me = omp_get_thread_num()
    if (s /= 'abcd' .or. any(arr /= ['ab', 'cd', 'ef'])) nbad = nbad + 1
    if (allocated(d) .or. allocated(da) .or. allocated(fa) .or. associated(pa)) nbad = nbad + 1
    !$omp barrier
    call set_all(me)
    !$omp barrier
    call check_all(me, nbad)
    !$omp end parallel
    print *, "set in a region", nbad
    if (nbad /= 0) error stop

    !$omp parallel num_threads(4) private(me) reduction(+:nbad)
    me = omp_get_thread_num()
    call check_all(me, nbad)
    !$omp barrier
    call append(blank, achar(iachar('a') + me))
    d = d // 'z'
    s = 'xy'
    arr(1)(2:2) = achar(iachar('A') + me)
    if (mod(me, 2) == 1) deallocate(da)
    !$omp barrier
    if (blank /= achar(iachar('0') + me) // achar(iachar('a') + me)) nbad = nbad + 1
    if (len(d) /= me + 2 .or. d(me + 2:) /= 'z') nbad = nbad + 1
    if (s /= 'xy  ' .or. arr(1) /= 'a' // achar(iachar('A') + me)) nbad = nbad + 1
    if (allocated(da) .neqv. mod(me, 2) == 0) nbad = nbad + 1
    !$omp end parallel
    print *, "used in a later region", nbad
    if (nbad /= 0) error stop
    if (blank /= '0a' .or. d /= '0z' .or. arr(1) /= 'aA') error stop

    !$omp parallel num_threads(4) private(me, c) reduction(+:nbad)
    me = omp_get_thread_num()
    c = repeat(achar(iachar('a') + me), me + 1)
    call saved(.true., c)
    c = ''
    !$omp barrier
    call saved(.false., c)
    if (c /= repeat(achar(iachar('a') + me), me + 1)) nbad = nbad + 1
    !$omp end parallel
    print *, "saved locals", nbad
    if (nbad /= 0) error stop

    !$omp parallel num_threads(4) reduction(+:nbad)
    call check_namelist(omp_get_thread_num(), nbad)
    !$omp end parallel
    print *, "namelist", nbad
    if (nbad /= 0) error stop
    print *, "ok"
end program openmp_threadprivate_07
