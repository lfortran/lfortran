module array_constructor_char_nonconst_len_01_mod
    implicit none
contains
    subroutine check_arr(x, exp_len, exp_size, exp1, exp2)
        character(len=*), intent(in) :: x(:)
        integer, intent(in) :: exp_len, exp_size
        character(len=*), intent(in), optional :: exp1, exp2
        if (len(x) /= exp_len) error stop 101
        if (size(x) /= exp_size) error stop 102
        if (present(exp1)) then
            if (x(1) /= exp1) error stop 103
        end if
        if (present(exp2)) then
            if (x(2) /= exp2) error stop 104
        end if
    end subroutine

    subroutine test_local_explicit(n)
        integer, intent(in) :: n
        character(len=n) :: d(2)
        d = [character(len=n) :: 'a', 'bcdef']
        if (len(d) /= n) error stop 201
        if (size(d) /= 2) error stop 202
        if (n == 3) then
            if (d(1) /= 'a  ') error stop 203
            if (d(2) /= 'bcd') error stop 204
        end if
    end subroutine
end module

program array_constructor_char_nonconst_len_01
    use array_constructor_char_nonconst_len_01_mod
    implicit none
    integer :: n, i
    character(:), allocatable :: a(:)
    character(len=4) :: s

    ! Padding and truncation with n = 3
    n = 3
    call check_arr([character(len=n) :: 'a', 'bc'], 3, 2, 'a  ', 'bc ')
    call check_arr([character(len=n) :: 'a', 'bcdef'], 3, 2, 'a  ', 'bcd')
    if (len([character(len=n) :: 'a', 'bc']) /= 3) error stop 1
    if (size([character(len=n) :: 'a', 'bc']) /= 2) error stop 2

    ! Single element
    call check_arr([character(len=n) :: 'a'], 3, 1, 'a  ')
    call check_arr([character(len=n) :: 'abcdef'], 3, 1, 'abc')

    ! Empty constructor
    call check_arr([character(len=n) ::], 3, 0)

    ! Zero length (n = 0)
    n = 0
    call check_arr([character(len=n) :: 'a', 'bc'], 0, 2, '', '')
    if (len([character(len=n) :: 'a', 'bc']) /= 0) error stop 3

    ! Non-trivial length expression
    n = 2
    call check_arr([character(len=n+2) :: 'a', 'bcdefg'], 4, 2, 'a   ', 'bcde')

    ! Mixed variable and literal elements
    s = 'xy  '
    n = 3
    call check_arr([character(len=n) :: s, 'z'], 3, 2, 'xy ', 'z  ')

    ! Implied-do loop inside typed character array constructor
    n = 3
    call check_arr([character(len=n) :: ('ab', i = 1, 2)], 3, 2, 'ab ', 'ab ')

    ! Assignment to deferred-length allocatable character array (and reassignment)
    n = 3
    a = [character(len=n) :: 'a', 'bcdef']
    if (len(a) /= 3 .or. size(a) /= 2) error stop 10
    if (a(1) /= 'a  ' .or. a(2) /= 'bcd') error stop 11

    n = 5
    a = [character(len=n) :: 'x', 'yz', '123456']
    if (len(a) /= 5 .or. size(a) /= 3) error stop 12
    if (a(1) /= 'x    ' .or. a(2) /= 'yz   ' .or. a(3) /= '12345') error stop 13

    n = 0
    a = [character(len=n) :: 'a', 'bc']
    if (len(a) /= 0 .or. size(a) /= 2) error stop 14
    if (a(1) /= '' .or. a(2) /= '') error stop 15

    ! Assignment to explicit-length local character array
    call test_local_explicit(3)

    ! Print statement
    n = 3
    print *, [character(len=n) :: 'a', 'bc']
end program
