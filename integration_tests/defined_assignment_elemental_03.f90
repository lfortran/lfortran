! An elemental defined assignment from an array constructor calls the
! overloaded subroutine for every element of the constructor.
module defined_assignment_elemental_03_mod
    implicit none
    type :: str_t
        character(len=:), allocatable :: raw
    end type
    type :: int_t
        integer :: v = 0
    end type
    interface assignment(=)
        module procedure assign_char, assign_int_t, assign_int
    end interface
contains
    elemental subroutine assign_char(lhs, rhs)
        type(str_t), intent(inout) :: lhs
        character(len=*), intent(in) :: rhs
        lhs%raw = rhs // '!'
    end subroutine

    elemental subroutine assign_int_t(lhs, rhs)
        type(int_t), intent(inout) :: lhs
        type(int_t), intent(in) :: rhs
        lhs%v = rhs%v + 100
    end subroutine

    elemental subroutine assign_int(lhs, rhs)
        type(int_t), intent(out) :: lhs
        integer, intent(in) :: rhs
        lhs%v = -rhs
    end subroutine
end module

program defined_assignment_elemental_03
    use defined_assignment_elemental_03_mod
    implicit none
    type(str_t) :: x(2), y(4)
    type(str_t), allocatable :: z(:)
    type(int_t) :: w(2), a, b, m(2, 2)
    x = ['abcde', 'fghij']
    if (x(1)%raw /= 'abcde!') error stop 1
    if (x(2)%raw /= 'fghij!') error stop 2
    y(2:3) = [character(len=2) :: 'u', 'vw']
    if (y(2)%raw /= 'u !') error stop 3
    if (y(3)%raw /= 'vw!') error stop 4
    allocate(z(2))
    z = ['k', 'l']
    if (z(1)%raw /= 'k!') error stop 5
    if (z(2)%raw /= 'l!') error stop 6
    a%v = 1
    b%v = 2
    w = [a, b]
    if (w(1)%v /= 101) error stop 7
    if (w(2)%v /= 102) error stop 8
    w = [4, 5]
    if (w(1)%v /= -4) error stop 9
    if (w(2)%v /= -5) error stop 10
    m = reshape([1, 2, 3, 4], [2, 2])
    if (m(1, 2)%v /= -3) error stop 11
    if (m(2, 2)%v /= -4) error stop 12
    print *, 'ok'
end program
