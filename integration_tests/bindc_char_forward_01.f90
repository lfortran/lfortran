! A bind(c) character(c_char) array dummy forwarded whole to non-bind(c)
! assumed-size, explicit-shape, assumed-shape, rank-2 and intent(out)
! function character dummies (issue #14209)
module bindc_char_forward_01_m
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    implicit none
    character(:), allocatable :: last_name
contains

    subroutine check_cchar(cs)
        character(kind=c_char), intent(in) :: cs(*)
        if (cs(1) /= 'w' .or. cs(2) /= 'x') error stop 1
    end subroutine

    subroutine check_assumed_len(b)
        character(*), intent(in) :: b(*)
        if (len(b) /= 1) error stop 2
        if (b(1) /= 'w' .or. b(2) /= 'x') error stop 3
    end subroutine

    subroutine check_flat(b)
        character(*), intent(in) :: b(*)
        if (b(1) /= 'a' .or. b(4) /= 'd') error stop 15
    end subroutine

    subroutine check_explicit(cs)
        character(kind=c_char), intent(in) :: cs(2)
        if (cs(1) /= 'w' .or. cs(2) /= 'x') error stop 8
    end subroutine

    ! The dummy's element length differs from the actual's (sequence
    ! association of the C characters)
    subroutine check_len4(b)
        character(len=4), intent(in) :: b(2)
        if (len(b) /= 4) error stop 9
        if (b(1) /= 'abcd' .or. b(2) /= 'efgh') error stop 10
    end subroutine

    subroutine check_shape(b)
        character(*), intent(in) :: b(:)
        if (size(b) /= 4 .or. len(b) /= 1) error stop 11
        if (b(1) /= 'a' .or. b(4) /= 'd') error stop 12
    end subroutine

    subroutine check_rank2(b)
        character(*), intent(in) :: b(2, 2)
        if (b(1, 1) /= 'a' .or. b(2, 1) /= 'b') error stop 13
        if (b(1, 2) /= 'c' .or. b(2, 2) /= 'd') error stop 14
    end subroutine

    integer function fill(b, n) result(r)
        character(len=1), intent(out) :: b(*)
        integer, intent(in) :: n
        integer :: i
        do i = 1, n
            b(i) = achar(64 + i)
        end do
        r = n
    end function

    subroutine set_last(cs)
        character(kind=c_char), intent(inout) :: cs(4)
        cs(4) = 'Z'
    end subroutine

    subroutine upcase(cs, n)
        character(kind=c_char), intent(inout) :: cs(*)
        integer, intent(in) :: n
        integer :: i
        do i = 1, n
            cs(i) = achar(iachar(cs(i)) - 32)
        end do
    end subroutine

    ! The null-terminated string conversion of the DFTB+ C API
    function fortran_char(cstring, maxlen)
        character(kind=c_char), intent(in) :: cstring(*)
        integer, intent(in), optional :: maxlen
        character(:, kind=c_char), allocatable :: fortran_char
        integer :: ii, maxlen0, n
        if (present(maxlen)) then
            maxlen0 = maxlen
        else
            maxlen0 = huge(maxlen0) - 1
        end if
        n = 0
        do ii = 1, maxlen0
            if (cstring(ii) == c_null_char) exit
            n = ii
        end do
        allocate(character(n) :: fortran_char)
        fortran_char = transfer(cstring(1:n), fortran_char)
    end function

    subroutine check_pair(s) bind(c, name="bindc_char_forward_01_check")
        character(kind=c_char), intent(in) :: s(*)
        call check_cchar(s)
        call check_assumed_len(s)
        call check_explicit(s)
    end subroutine

    subroutine check_eight(s) bind(c, name="bindc_char_forward_01_check8")
        character(kind=c_char), intent(in) :: s(*)
        call check_len4(s)
    end subroutine

    subroutine check_fixed(s) bind(c, name="bindc_char_forward_01_fixed")
        character(kind=c_char), intent(in) :: s(4)
        call check_shape(s)
    end subroutine

    subroutine check_2d(s) bind(c, name="bindc_char_forward_01_2d")
        character(kind=c_char), intent(in) :: s(2, *)
        call check_rank2(s)
        call check_flat(s)
    end subroutine

    subroutine fill_c(s) bind(c, name="bindc_char_forward_01_fill")
        character(kind=c_char), intent(inout) :: s(*)
        if (fill(s, 4) /= 4) error stop 16
    end subroutine

    subroutine upcase_c(s, n) bind(c, name="bindc_char_forward_01_upcase")
        character(kind=c_char), intent(inout) :: s(*)
        integer(c_int), value :: n
        call upcase(s, n)
        call set_last(s)
    end subroutine

    subroutine set_name(name) bind(c, name="bindc_char_forward_01_set_name")
        character(kind=c_char), intent(in) :: name(*)
        last_name = fortran_char(name)
    end subroutine

end module

program bindc_char_forward_01
    use, intrinsic :: iso_c_binding, only: c_char, c_null_char
    use bindc_char_forward_01_m, only: check_pair, check_eight, upcase_c, &
        set_name, last_name, check_fixed, check_2d, fill_c
    implicit none
    character(kind=c_char) :: a(2) = ['w', 'x']
    character(kind=c_char) :: buf(4) = ['a', 'b', 'c', 'd']
    character(kind=c_char) :: cname(12)
    character(kind=c_char) :: eight(8) = ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h']
    character(kind=c_char) :: four(4) = ['a', 'b', 'c', 'd']
    character(kind=c_char) :: grid(2, 2) = reshape(['a', 'b', 'c', 'd'], [2, 2])

    call check_pair(a)
    call check_eight(eight)
    call check_fixed(four)
    call check_2d(grid)
    call fill_c(four)
    if (four(1) /= 'A' .or. four(3) /= 'C' .or. four(4) /= 'D') error stop 17

    call upcase_c(buf, 3)
    if (buf(1) /= 'A' .or. buf(2) /= 'B' .or. buf(3) /= 'C') error stop 4
    if (buf(4) /= 'Z') error stop 5

    cname = [character(kind=c_char) :: 'd', 'f', 't', 'b', '_', 'i', 'n', &
        '.', 'h', 's', 'd', c_null_char]
    call set_name(cname)
    if (len(last_name) /= 11) error stop 6
    if (last_name /= 'dftb_in.hsd') error stop 7
    print '(a)', last_name
end program
