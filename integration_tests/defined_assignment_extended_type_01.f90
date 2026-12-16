! An extended type adds its own specific to an inherited generic
! assignment(=). The inherited specific has a non-polymorphic dummy of the
! parent type, which is not type compatible with an object of the extended
! type, so the assignment of two objects of the extended type calls the
! specific of the extended type. Each specific adds a different offset, so
! the result tells which one ran (an intrinsic assignment would add none).
! See https://github.com/lfortran/lfortran/issues/20117

module defined_assignment_extended_type_01_mod1
    implicit none

    type :: base_t
        integer :: b = 0
    contains
        procedure :: base_copy
        generic :: assignment(=) => base_copy
    end type

    type, extends(base_t) :: child_t
        integer :: c = 0
    contains
        procedure :: child_copy
        generic :: assignment(=) => child_copy
    end type

    type, extends(child_t) :: grandchild_t
        integer :: g = 0
    contains
        procedure :: grandchild_copy
        generic :: assignment(=) => grandchild_copy
    end type

    ! The specific of the extended type has a polymorphic right-hand side.
    type, extends(base_t) :: poly_t
        integer :: p = 0
    contains
        procedure :: poly_copy
        generic :: assignment(=) => poly_copy
    end type

    type :: elem_base_t
        integer :: b = 0
    contains
        procedure :: elem_base_copy
        generic :: assignment(=) => elem_base_copy
    end type

    type, extends(elem_base_t) :: elem_child_t
        integer :: c = 0
    contains
        procedure :: elem_child_copy
        generic :: assignment(=) => elem_child_copy
    end type

contains

    subroutine base_copy(this, rhs)
        class(base_t), intent(inout) :: this
        type(base_t), intent(in) :: rhs
        this%b = rhs%b + 100
    end subroutine

    subroutine child_copy(this, rhs)
        class(child_t), intent(inout) :: this
        type(child_t), intent(in) :: rhs
        this%b = rhs%b + 200
        this%c = rhs%c + 200
    end subroutine

    subroutine grandchild_copy(this, rhs)
        class(grandchild_t), intent(inout) :: this
        type(grandchild_t), intent(in) :: rhs
        this%b = rhs%b + 300
        this%c = rhs%c + 300
        this%g = rhs%g + 300
    end subroutine

    subroutine poly_copy(this, rhs)
        class(poly_t), intent(inout) :: this
        class(poly_t), intent(in) :: rhs
        this%b = rhs%b + 400
        this%p = rhs%p + 400
    end subroutine

    elemental subroutine elem_base_copy(this, rhs)
        class(elem_base_t), intent(inout) :: this
        type(elem_base_t), intent(in) :: rhs
        this%b = rhs%b + 500
    end subroutine

    elemental subroutine elem_child_copy(this, rhs)
        class(elem_child_t), intent(inout) :: this
        type(elem_child_t), intent(in) :: rhs
        this%b = rhs%b + 600
        this%c = rhs%c + 600
    end subroutine

    function make_child(b, c) result(r)
        integer, intent(in) :: b, c
        type(child_t) :: r
        r%b = b
        r%c = c
    end function

    subroutine assign_to_class(lhs, rhs)
        class(child_t), intent(inout) :: lhs
        type(child_t), intent(in) :: rhs
        lhs = rhs
    end subroutine

end module

! The extended type is declared in another module than its parent.
module defined_assignment_extended_type_01_mod2
    use defined_assignment_extended_type_01_mod1, only: base_t
    implicit none

    type, extends(base_t) :: other_t
        integer :: o = 0
    contains
        procedure :: other_copy
        generic :: assignment(=) => other_copy
    end type

contains

    subroutine other_copy(this, rhs)
        class(other_t), intent(inout) :: this
        type(other_t), intent(in) :: rhs
        this%b = rhs%b + 700
        this%o = rhs%o + 700
    end subroutine

end module

! The generic is an interface block instead of a type-bound generic.
module defined_assignment_extended_type_01_mod3
    implicit none

    type :: ibase_t
        integer :: b = 0
    end type

    type, extends(ibase_t) :: ichild_t
        integer :: c = 0
    end type

    interface assignment(=)
        module procedure ibase_copy, ichild_copy
    end interface

contains

    subroutine ibase_copy(lhs, rhs)
        type(ibase_t), intent(inout) :: lhs
        type(ibase_t), intent(in) :: rhs
        lhs%b = rhs%b + 800
    end subroutine

    subroutine ichild_copy(lhs, rhs)
        type(ichild_t), intent(inout) :: lhs
        type(ichild_t), intent(in) :: rhs
        lhs%b = rhs%b + 900
        lhs%c = rhs%c + 900
    end subroutine

    subroutine check_interface_block()
        type(ibase_t) :: x, y
        type(ichild_t) :: a, b

        y%b = 1
        x = y
        if (x%b /= 801) error stop

        b%b = 1
        b%c = 2
        a = b
        if (a%b /= 901 .or. a%c /= 902) error stop
    end subroutine

end module

! The specific for the extended type is listed first. An object of the parent
! type is not type compatible with a dummy of the extended type, polymorphic
! or not, so the assignment skips that specific and takes a later one.
module defined_assignment_extended_type_01_mod4
    implicit none

    type :: rbase_t
        integer :: b = 0
    end type

    type, extends(rbase_t) :: rchild_t
        integer :: c = 0
    end type

    interface assignment(=)
        module procedure rchild_copy, rbase_copy, rchild_from_base
        module procedure rchild_from_int, rbase_from_int
    end interface

contains

    subroutine rchild_copy(lhs, rhs)
        type(rchild_t), intent(inout) :: lhs
        type(rchild_t), intent(in) :: rhs
        lhs%b = rhs%b + 1000
        lhs%c = rhs%c + 1000
    end subroutine

    subroutine rbase_copy(lhs, rhs)
        type(rbase_t), intent(inout) :: lhs
        type(rbase_t), intent(in) :: rhs
        lhs%b = rhs%b + 1100
    end subroutine

    subroutine rchild_from_base(lhs, rhs)
        type(rchild_t), intent(inout) :: lhs
        type(rbase_t), intent(in) :: rhs
        lhs%b = rhs%b + 1200
    end subroutine

    subroutine rchild_from_int(lhs, rhs)
        class(rchild_t), intent(inout) :: lhs
        integer, intent(in) :: rhs
        lhs%b = rhs + 1300
    end subroutine

    subroutine rbase_from_int(lhs, rhs)
        type(rbase_t), intent(inout) :: lhs
        integer, intent(in) :: rhs
        lhs%b = rhs + 1400
    end subroutine

    subroutine check_extended_type_listed_first()
        type(rbase_t) :: x, y
        type(rchild_t) :: a, b

        ! Neither operand matches the non-polymorphic dummies of rchild_copy.
        y%b = 1
        x = y
        if (x%b /= 1101) error stop

        b%b = 1
        b%c = 2
        a = b
        if (a%b /= 1001 .or. a%c /= 1002) error stop

        ! Only the right-hand side does not match rchild_copy.
        a = y
        if (a%b /= 1201 .or. a%c /= 1002) error stop

        ! The variable does not match the polymorphic dummy of rchild_from_int.
        x = 3
        if (x%b /= 1403) error stop
        a = 4
        if (a%b /= 1304 .or. a%c /= 1002) error stop
    end subroutine

end module

program defined_assignment_extended_type_01
    use defined_assignment_extended_type_01_mod1
    use defined_assignment_extended_type_01_mod2, only: other_t
    use defined_assignment_extended_type_01_mod3, only: check_interface_block
    use defined_assignment_extended_type_01_mod4, only: check_extended_type_listed_first
    implicit none
    type(base_t) :: x, y
    type(child_t) :: a, b
    type(grandchild_t) :: g1, g2
    type(poly_t) :: p1, p2
    type(other_t) :: o1, o2
    type(child_t), allocatable :: aa, ab
    class(child_t), allocatable :: ca
    type(elem_child_t) :: ea(3), eb(3), es

    ! The parent type itself still uses its own specific.
    y%b = 1
    x = y
    if (x%b /= 101) error stop

    b%b = 1
    b%c = 2
    a = b
    if (a%b /= 201 .or. a%c /= 202) error stop

    ! Two levels of extension.
    g2%b = 1
    g2%c = 2
    g2%g = 3
    g1 = g2
    if (g1%b /= 301 .or. g1%c /= 302 .or. g1%g /= 303) error stop

    p2%b = 1
    p2%p = 2
    p1 = p2
    if (p1%b /= 401 .or. p1%p /= 402) error stop

    o2%b = 1
    o2%o = 2
    o1 = o2
    if (o1%b /= 701 .or. o1%o /= 702) error stop

    ! The right-hand side is a function result or a structure constructor.
    a = make_child(3, 4)
    if (a%b /= 203 .or. a%c /= 204) error stop
    a = child_t(5, 6)
    if (a%b /= 205 .or. a%c /= 206) error stop

    allocate(aa, ab)
    ab%b = 7
    ab%c = 8
    aa = ab
    if (aa%b /= 207 .or. aa%c /= 208) error stop

    ! The variable is polymorphic.
    allocate(ca)
    ca = b
    if (ca%b /= 201 .or. ca%c /= 202) error stop
    call assign_to_class(a, ab)
    if (a%b /= 207 .or. a%c /= 208) error stop
    deallocate(ca)
    allocate(grandchild_t :: ca)
    call assign_to_class(ca, b)
    if (ca%b /= 201 .or. ca%c /= 202) error stop

    ! Elemental specifics: array = array, array = scalar, element = element.
    eb%b = [1, 2, 3]
    eb%c = [4, 5, 6]
    ea = eb
    if (any(ea%b /= [601, 602, 603]) .or. any(ea%c /= [604, 605, 606])) error stop
    es%b = 7
    es%c = 8
    ea = es
    if (any(ea%b /= 607) .or. any(ea%c /= 608)) error stop
    ea(1) = eb(3)
    if (ea(1)%b /= 603 .or. ea(1)%c /= 606) error stop

    call check_interface_block()
    call check_extended_type_listed_first()

    print *, a%b, a%c, g1%g, p1%p, o1%o, ea(1)%b
end program
