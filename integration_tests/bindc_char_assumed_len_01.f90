module bindc_char_assumed_len_01_m
    use iso_c_binding, only: c_char, c_int
    implicit none
contains

    subroutine shape_dummy(s) bind(c)
        character(kind=c_char, len=*), intent(inout) :: s(:)
        character(len=3) :: t
        if (size(s) /= 2) error stop 1
        if (len(s) /= 3) error stop 2
        if (len(s(2)) /= 3) error stop 3
        if (s(1) /= 'abc') error stop 4
        if (s(2) /= 'def') error stop 5
        t = s(2)
        if (t /= 'def') error stop 6
        if (s(2)(2:3) /= 'ef') error stop 7
        s(1) = 'xyz'
        if (s(1) /= 'xyz') error stop 8
    end subroutine

    subroutine rank_dummy(s) bind(c)
        character(kind=c_char, len=*), intent(in) :: s(..)
        if (len(s) /= 4) error stop 11
        select rank (s)
        rank (1)
            if (size(s) /= 3) error stop 12
            if (len(s) /= 4) error stop 13
            if (s(1) /= 'ghij') error stop 14
            if (s(3) /= 'opqr') error stop 15
        rank default
            error stop 16
        end select
    end subroutine

    subroutine len1_dummy(s) bind(c)
        character(kind=c_char), intent(in) :: s(:)
        if (size(s) /= 2) error stop 31
        if (len(s) /= 1) error stop 32
        if (s(2) /= 'b') error stop 33
    end subroutine

    ! 100*size + len when present, -1 when absent
    integer(c_int) function opt_shape(s) bind(c)
        character(kind=c_char, len=*), intent(in), optional :: s(:)
        opt_shape = -1
        if (present(s)) opt_shape = 100*size(s) + len(s)
    end function

    integer(c_int) function opt_rank(s) bind(c)
        character(kind=c_char, len=*), intent(in), optional :: s(..)
        opt_rank = -1
        if (present(s)) opt_rank = 100*size(s) + len(s)
    end function

    integer(c_int) function opt_shape_dk(s) bind(c)
        character(len=*), intent(in), optional :: s(:)
        opt_shape_dk = -1
        if (present(s)) opt_shape_dk = 100*size(s) + len(s)
    end function

    integer(c_int) function opt_rank_dk(s) bind(c)
        character(len=*), intent(in), optional :: s(..)
        opt_rank_dk = -1
        if (present(s)) opt_rank_dk = 100*size(s) + len(s)
    end function

    ! Integer dummies: 100*size when present, -1 when absent
    integer(c_int) function opt_ishape(s) bind(c)
        integer(c_int), intent(in), optional :: s(:)
        opt_ishape = -1
        if (present(s)) opt_ishape = 100*size(s)
    end function

    integer(c_int) function opt_irank(s) bind(c)
        integer(c_int), intent(in), optional :: s(..)
        opt_irank = -1
        if (present(s)) opt_irank = 100*size(s)
    end function

    subroutine plain_ifwd(r, a)
        integer, intent(out) :: r(4)
        integer(c_int), intent(in), optional :: a(:)
        r = [opt_ishape(a), opt_irank(a), opt_ishape(a), opt_irank(a)]
    end subroutine

    subroutine bindc_ifwd(r, a, b, d) bind(c)
        integer(c_int), intent(out) :: r(4)
        integer(c_int), intent(in), optional :: a(:), b(3), d
        r = [opt_ishape(a), opt_irank(a), opt_irank(b), opt_irank(d)]
    end subroutine

    ! Not bind(c): forwards its own optional dummies
    subroutine plain_fwd(r, a, b)
        integer, intent(out) :: r(4)
        character(kind=c_char, len=*), intent(in), optional :: a(:)
        character(len=*), intent(in), optional :: b(:)
        r(1) = opt_shape(a)
        r(2) = opt_rank(a)
        r(3) = opt_shape_dk(b)
        r(4) = opt_rank_dk(b)
    end subroutine

    ! bind(c): forwards its own optional dummies
    subroutine bindc_fwd(r, a, b) bind(c)
        integer(c_int), intent(out) :: r(4)
        character(kind=c_char, len=*), intent(in), optional :: a(:)
        character(len=*), intent(in), optional :: b(..)
        r(1) = opt_shape(a)
        r(2) = opt_rank(a)
        r(3) = opt_rank(b)
        r(4) = opt_rank_dk(b)
    end subroutine

    ! All four results of an actual
    subroutine opt_all(r, s)
        integer, intent(out) :: r(4)
        character(kind=c_char, len=*), intent(in) :: s(:)
        r(1) = opt_shape(s)
        r(2) = opt_rank(s)
        r(3) = opt_shape_dk(s)
        r(4) = opt_rank_dk(s)
    end subroutine

    subroutine check(r, expected, code)
        integer, intent(in) :: r(4), expected, code
        if (any(r /= expected)) then
            print *, code, r
            error stop code
        end if
    end subroutine

end module

program bindc_char_assumed_len_01
    use bindc_char_assumed_len_01_m
    implicit none
    character(len=3) :: a(2)
    character(len=3), target :: arr(4)
    character(len=0), target :: z(2)
    character(kind=c_char, len=:), pointer :: pa(:)
    character(len=3), pointer :: pd(:)
    character(kind=c_char, len=:), allocatable :: aa(:)
    integer(c_int), target :: it(5)
    integer(c_int), pointer :: ip(:)
    integer :: r(4)
    a = ['abc', 'def']
    call shape_dummy(a)
    if (a(1) /= 'xyz') error stop 21
    if (a(2) /= 'def') error stop 22
    call rank_dummy(['ghij', 'klmn', 'opqr'])
    call len1_dummy(['a', 'b'])

    ! Optional dummies: absent, directly or forwarded from a procedure
    ! that is bind(c) or not, or present, even with zero size or length
    arr = ['abc', 'def', 'ghi', 'jkl']
    r = [opt_shape(), opt_rank(), opt_shape_dk(), opt_rank_dk()]
    call check(r, -1, 40)
    call plain_fwd(r)
    call check(r, -1, 41)
    call plain_fwd(r, arr, arr)
    call check(r, 403, 42)
    call plain_fwd(r, arr(2:1), arr(2:1))
    call check(r, 3, 43)
    call bindc_fwd(r)
    call check(r, -1, 44)
    call bindc_fwd(r, arr, arr)
    call check(r, 403, 45)
    call bindc_fwd(r, arr(2:1), arr(2:1))
    call check(r, 3, 46)
    call opt_all(r, arr)
    call check(r, 403, 47)
    pa => arr(2:3)
    pd => arr(2:4)
    r = [opt_shape(pa), opt_rank(pa), opt_shape_dk(pd), opt_rank_dk(pd)]
    if (any(r /= [203, 203, 303, 303])) error stop 48
    pa => arr(3:2)
    pd => arr(3:2)
    r = [opt_shape(pa), opt_rank(pa), opt_shape_dk(pd), opt_rank_dk(pd)]
    call check(r, 3, 49)
    allocate(character(len=3) :: aa(0))
    r = [opt_shape(aa), opt_rank(aa), opt_shape_dk(aa), opt_rank_dk(aa)]
    call check(r, 3, 50)
#ifndef __GFORTRAN__
    ! GFortran 15 crashes on these: zero-length elements are present, and
    ! a disassociated pointer actual is absent
    call opt_all(r, z)
    call check(r, 200, 51)
    pa => z
    r = [opt_shape(pa), opt_rank(pa), opt_shape_dk(pa), opt_rank_dk(pa)]
    call check(r, 200, 52)
    deallocate(aa)
    allocate(character(len=0) :: aa(2))
    r = [opt_shape(aa), opt_rank(aa), opt_shape_dk(aa), opt_rank_dk(aa)]
    call check(r, 200, 53)
    nullify(pa)
    nullify(pd)
    r = [opt_shape(pa), opt_rank(pa), opt_shape_dk(pd), opt_rank_dk(pd)]
    call check(r, -1, 54)
#endif

    ! The same for integer dummies
    it = [1, 2, 3, 4, 5]
    call plain_ifwd(r)
    call check(r, -1, 55)
    call plain_ifwd(r, it)
    call check(r, 500, 56)
    call bindc_ifwd(r)
    call check(r, -1, 57)
    call bindc_ifwd(r, it, it, it(1))
    if (any(r /= [500, 500, 300, 100])) error stop 58
#ifndef __GFORTRAN__
    nullify(ip)
    r = [opt_ishape(ip), opt_irank(ip), opt_ishape(ip), opt_irank(ip)]
    call check(r, -1, 59)
#endif
    print *, "ok"
end program
