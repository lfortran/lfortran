module conditional_arg_04_mod
    implicit none

    type :: string
        character(:), allocatable :: s
    end type string

    interface string
        module procedure new_string
    end interface string

contains

    function new_string(s) result(r)
        character(len=*), intent(in) :: s
        type(string) :: r
        r%s = s
    end function new_string

    ! The dummy array `string` hides the generic `string` of the module, so
    ! `( c ? 1 : 2 )` is a conditional expression that subscripts the array,
    ! not a conditional argument of the generic.
    integer function pick(string, c)
        integer, intent(in) :: string(:)
        logical, intent(in) :: c
        pick = string( ( c ? 1 : 2 ) )
    end function pick

    ! The operands of a conditional expression may differ in the allocatable
    ! attribute; the consequents of a conditional argument of a generic may
    ! not (C1545), so this is accepted only as a vector subscript.
    integer function pick_sum(string, c)
        integer, intent(in) :: string(:)
        logical, intent(in) :: c
        integer, allocatable :: p(:)
        integer :: u(1)
        allocate(p(2))
        p = [2, 3]
        u = [1]
        pick_sum = sum(string( ( c ? p : u ) ))
    end function pick_sum

    ! An array element is a variable, whatever its subscript is: it can be
    ! assigned to and it can be associated with an intent(inout) dummy
    subroutine set(string, c)
        integer, intent(inout) :: string(:)
        logical, intent(in) :: c
        string( ( c ? 3 : 1 ) ) = 5
        call bump(string( ( c ? 1 : 3 ) ))
    end subroutine set

    subroutine bump(x)
        integer, intent(inout) :: x
        x = x + 1
    end subroutine bump

end module conditional_arg_04_mod

! Fortran 2023: a name followed by a parenthesized list is a procedure
! reference or an array element, and only the symbol tells whether
! `( c ? a : b )` in the list is a conditional argument (R1526) or a
! conditional expression (R1002). A local array named like a derived type
! that also has a generic interface in the host is an array.
!
! This test is not labelled `gfortran`, like the other conditional_arg tests.
program conditional_arg_04
    use conditional_arg_04_mod
    implicit none
    integer :: v(3)

    if (pick([10, 20], .true.) /= 10) error stop 1
    if (pick([10, 20], .false.) /= 20) error stop 2
    if (pick_sum([10, 20, 30], .true.) /= 50) error stop 3
    if (pick_sum([10, 20, 30], .false.) /= 10) error stop 4

    v = [10, 20, 30]
    call set(v, .true.)
    if (any(v /= [11, 20, 5])) error stop 5
    call set(v, .false.)
    if (any(v /= [5, 20, 6])) error stop 6

    ! the type and its generic are use associated into the host
    if (pick_inner([7, 8], .true.) /= 8) error stop 7
    if (pick_inner([7, 8], .false.) /= 7) error stop 8

    print *, "ok"

contains

    integer function pick_inner(string, c)
        integer, intent(in) :: string(2)
        logical, intent(in) :: c
        pick_inner = string( ( c ? 2 : 1 ) )
    end function pick_inner

end program conditional_arg_04
