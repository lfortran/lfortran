! An elemental defined assignment from an array constructor calls the
! overloaded subroutine for every element of the constructor.
module defined_assignment_elemental_03_mod
    implicit none
    type :: str_t
        character(len=:), allocatable :: raw
    end type
    interface assignment(=)
        module procedure assign_char
    end interface
contains
    elemental subroutine assign_char(lhs, rhs)
        type(str_t), intent(inout) :: lhs
        character(len=*), intent(in) :: rhs
        lhs%raw = rhs // '!'
    end subroutine
end module

program defined_assignment_elemental_03
    use defined_assignment_elemental_03_mod
    implicit none
    type(str_t) :: x(2), y(4)
    type(str_t), allocatable :: z(:)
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
    print *, 'ok'
end program
