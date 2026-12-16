! An extended type defines no assignment(=) for two objects of its own type,
! while a type it extends has a type-bound generic assignment(=) whose
! right-hand side is a non-polymorphic object of that parent type. The
! assignment of the extended type is then intrinsic: the inherited procedure
! is applied to the parent component only and the other components are
! copied (F2018 10.2.1.3 p13), whether the right-hand side is a variable or a
! structure constructor. Every defined assignment adds an offset, so "applied
! to the parent component", "applied to the whole object" and "plain copy"
! give different results.
! See https://github.com/lfortran/lfortran/issues/20117

module defined_assignment_extended_type_02_mod1
    implicit none
    private
    public :: base_t, out_base_t, inout_base_t, elem_base_t
    public :: nbase, last_dynamic_type

    type :: base_t
        integer :: b = 0
    contains
        procedure :: base_copy
        generic :: assignment(=) => base_copy
    end type

    ! The passed object is intent(out): `tag` and `keys` are reset.
    type :: out_base_t
        integer :: b = 0
        integer :: tag = 7
        integer, allocatable :: keys(:)
    contains
        procedure :: out_copy
        generic :: assignment(=) => out_copy
    end type

    ! The passed object is intent(inout): `count` belongs to the variable.
    type :: inout_base_t
        integer :: b = 0
        integer :: count = 0
    contains
        procedure :: inout_copy
        generic :: assignment(=) => inout_copy
    end type

    type :: elem_base_t
        integer :: b = 0
    contains
        procedure :: elem_copy
        generic :: assignment(=) => elem_copy
    end type

    integer :: nbase = 0
    integer :: last_dynamic_type = 0

contains

    subroutine base_copy(this, rhs)
        class(base_t), intent(inout) :: this
        type(base_t), intent(in) :: rhs
        nbase = nbase + 1
        select type (this)
        type is (base_t)
            last_dynamic_type = 1
        class default
            last_dynamic_type = 2
        end select
        this%b = rhs%b + 100
    end subroutine

    subroutine out_copy(this, rhs)
        class(out_base_t), intent(out) :: this
        type(out_base_t), intent(in) :: rhs
        this%b = rhs%b + 100
    end subroutine

    subroutine inout_copy(this, rhs)
        class(inout_base_t), intent(inout) :: this
        type(inout_base_t), intent(in) :: rhs
        this%b = rhs%b + 100
        this%count = this%count + 1
    end subroutine

    elemental subroutine elem_copy(this, rhs)
        class(elem_base_t), intent(inout) :: this
        type(elem_base_t), intent(in) :: rhs
        this%b = rhs%b + 100
    end subroutine

end module

! The extended types are declared in another module, which does not import
! the procedures of the parent types.
module defined_assignment_extended_type_02_mod2
    use defined_assignment_extended_type_02_mod1, only: base_t, out_base_t, &
        inout_base_t, elem_base_t
    implicit none
    private
    public :: child_t, mid_t, grand_t, out_child_t, inout_child_t
    public :: elem_child_t, inner_t, with_inner_t, with_inner_child_t
    public :: int_child_t, plain_base_t, copy_mid_t, copy_grand_t, holder_t
    public :: ninner, nmid, nint

    type, extends(base_t) :: child_t
        integer :: c = -1
        character(:), allocatable :: name
        integer, allocatable :: arr(:)
    end type

    ! Two levels of extension, only the base type defines assignment(=).
    type, extends(base_t) :: mid_t
        integer :: m = 0
    end type

    type, extends(mid_t) :: grand_t
        integer :: g = 0
        character(:), allocatable :: name
    end type

    type, extends(out_base_t) :: out_child_t
        integer :: c = 5
        character(:), allocatable :: name
    end type

    type, extends(inout_base_t) :: inout_child_t
        integer :: c = 5
    end type

    type, extends(elem_base_t) :: elem_child_t
        integer :: c = 0
        character(:), allocatable :: name
    end type

    ! A component of the extended type has a defined assignment of its own,
    ! and a further extension inherits that component.
    type :: inner_t
        integer :: v = 0
    contains
        procedure :: inner_copy
        generic :: assignment(=) => inner_copy
    end type

    type, extends(base_t) :: with_inner_t
        type(inner_t) :: in
        integer :: c = 0
    end type

    type, extends(with_inner_t) :: with_inner_child_t
        integer :: d = 0
    end type

    ! The extended type adds a specific for another right-hand side only.
    type, extends(base_t) :: int_child_t
        integer :: c = 0
    contains
        procedure :: child_from_int
        generic :: assignment(=) => child_from_int
    end type

    ! Two levels of extension, only the middle type defines assignment(=).
    type :: plain_base_t
        integer :: b = 0
    end type

    type, extends(plain_base_t) :: copy_mid_t
        integer :: m = 0
    contains
        procedure :: mid_copy
        generic :: assignment(=) => mid_copy
    end type

    type, extends(copy_mid_t) :: copy_grand_t
        integer :: g = 0
        character(:), allocatable :: name
    end type

    type :: holder_t
        type(mid_t) :: item
    end type

    integer :: ninner = 0, nmid = 0, nint = 0

contains

    subroutine inner_copy(this, rhs)
        class(inner_t), intent(inout) :: this
        type(inner_t), intent(in) :: rhs
        ninner = ninner + 1
        this%v = rhs%v + 1000
    end subroutine

    subroutine child_from_int(this, rhs)
        class(int_child_t), intent(inout) :: this
        integer, intent(in) :: rhs
        nint = nint + 1
        this%c = rhs + 500
    end subroutine

    subroutine mid_copy(this, rhs)
        class(copy_mid_t), intent(inout) :: this
        type(copy_mid_t), intent(in) :: rhs
        nmid = nmid + 1
        this%b = rhs%b + 1000
        this%m = rhs%m + 100
    end subroutine

end module

program defined_assignment_extended_type_02
    use defined_assignment_extended_type_02_mod1, only: base_t, nbase, &
        last_dynamic_type
    use defined_assignment_extended_type_02_mod2
    implicit none

    type, extends(child_t) :: local_grand_t
        integer :: g = 0
    end type

    type(child_t) :: a, b, c
    type(mid_t) :: m1, m2, m3, marr(2)
    type(mid_t), allocatable :: s
    type(grand_t) :: g1, g2
    type(local_grand_t) :: l1, l2
    type(out_child_t) :: o1, o2
    type(inout_child_t) :: i1, i2
    type(elem_child_t) :: e1(3), e2(3)
    type(with_inner_t) :: w1, w2
    type(with_inner_child_t) :: wc
    type(int_child_t) :: n1, n2
    type(copy_grand_t) :: cg1, cg2
    type(holder_t) :: h
    integer :: i

    ! Scalar with allocatable components.
    b%b = 2
    b%c = 3
    b%name = 'world'
    allocate(b%arr(3))
    b%arr = [1, 2, 3]
    a = b
    if (nbase /= 1) error stop
    if (last_dynamic_type /= 1) error stop
    if (a%b /= 102) error stop
    if (a%c /= 3) error stop
    if (.not. allocated(a%name)) error stop
    if (a%name /= 'world') error stop
    if (.not. allocated(a%arr)) error stop
    if (size(a%arr) /= 3) error stop
    if (any(a%arr /= [1, 2, 3])) error stop
    b%arr(1) = 99
    if (a%arr(1) /= 1) error stop

    ! Reassignment with other lengths, then with unallocated components.
    b%b = 5
    b%name = 'longer name'
    deallocate(b%arr)
    allocate(b%arr(5))
    b%arr = [10, 20, 30, 40, 50]
    a = b
    if (nbase /= 2) error stop
    if (a%b /= 105) error stop
    if (len(a%name) /= 11) error stop
    if (a%name /= 'longer name') error stop
    if (size(a%arr) /= 5) error stop
    if (a%arr(5) /= 50) error stop
    c%b = 8
    a = c
    if (nbase /= 3) error stop
    if (a%b /= 108) error stop
    if (a%c /= -1) error stop
    if (allocated(a%name)) error stop
    if (allocated(a%arr)) error stop

    ! Parenthesized right-hand side.
    a = (b)
    if (nbase /= 4) error stop
    if (a%b /= 105) error stop
    if (a%name /= 'longer name') error stop

    ! The parent component itself is still assigned by the procedure.
    a%base_t = b%base_t
    if (nbase /= 5) error stop
    if (a%b /= 105) error stop

    ! Two levels of extension, only the base type defines assignment(=).
    m2%b = 2
    m2%m = 3
    m1 = m2
    if (nbase /= 6) error stop
    if (m1%b /= 102) error stop
    if (m1%m /= 3) error stop
    g2%b = 4
    g2%m = 5
    g2%g = 6
    g2%name = 'grand'
    g1 = g2
    if (nbase /= 7) error stop
    if (last_dynamic_type /= 1) error stop
    if (g1%b /= 104) error stop
    if (g1%m /= 5) error stop
    if (g1%g /= 6) error stop
    if (g1%name /= 'grand') error stop

    ! Dummy arguments, scalar allocatable left-hand side.
    call copy_dummy(m3, m2)
    if (nbase /= 8) error stop
    if (m3%b /= 102) error stop
    if (m3%m /= 3) error stop
    s = m2
    if (nbase /= 9) error stop
    if (.not. allocated(s)) error stop
    if (s%b /= 102) error stop
    if (s%m /= 3) error stop

    ! Extended type declared in the program.
    l2%b = 5
    l2%c = 6
    l2%g = 7
    l2%name = 'local'
    l1 = l2
    if (nbase /= 10) error stop
    if (l1%b /= 105) error stop
    if (l1%c /= 6) error stop
    if (l1%g /= 7) error stop
    if (l1%name /= 'local') error stop

    ! intent(out) passed object: only the parent component is reset.
    o2%b = 2
    o2%tag = 9
    allocate(o2%keys(3))
    o2%keys = [1, 2, 3]
    o2%c = 3
    o2%name = 'out'
    o1%tag = 8
    o1%c = 4
    allocate(o1%keys(2))
    o1%keys = [4, 5]
    o1%name = 'old value'
    o1 = o2
    if (o1%b /= 102) error stop
    if (o1%tag /= 7) error stop
    if (allocated(o1%keys)) error stop
    if (o1%c /= 3) error stop
    if (o1%name /= 'out') error stop

    ! intent(inout) passed object: it is the parent component of the variable.
    i2%b = 2
    i2%count = 50
    i2%c = 3
    i1%count = 10
    i1 = i2
    if (i1%b /= 102) error stop
    if (i1%count /= 11) error stop
    if (i1%c /= 3) error stop
    i1 = i2
    if (i1%count /= 12) error stop

    ! Elemental specific, array operands.
    do i = 1, 3
        e2(i)%b = i
        e2(i)%c = 10*i
        e2(i)%name = repeat('x', i)
    end do
    e1 = e2
    if (any(e1%b /= [101, 102, 103])) error stop
    if (any(e1%c /= [10, 20, 30])) error stop
    if (e1(3)%name /= 'xxx') error stop
    e1 = e2(2)
    if (any(e1%b /= 102)) error stop
    if (any(e1%c /= 20)) error stop
    e1(1:2) = e2(2:3)
    if (any(e1%b /= [102, 103, 102])) error stop
    if (any(e1%c /= [20, 30, 20])) error stop

    ! A component with a defined assignment of its own.
    w2%b = 2
    w2%c = 3
    w2%in%v = 4
    nbase = 0
    w1 = w2
    if (nbase /= 1) error stop
    if (ninner /= 1) error stop
    if (w1%b /= 102) error stop
    if (w1%c /= 3) error stop
    if (w1%in%v /= 1004) error stop

    ! The extended type adds a specific for an integer right-hand side only.
    n2%b = 2
    n2%c = 3
    n1 = n2
    if (nbase /= 2) error stop
    if (nint /= 0) error stop
    if (n1%b /= 102) error stop
    if (n1%c /= 3) error stop
    n1 = 7
    if (nbase /= 2) error stop
    if (nint /= 1) error stop
    if (n1%b /= 102) error stop
    if (n1%c /= 507) error stop

    ! Two levels of extension, only the middle type defines assignment(=).
    cg2%b = 4
    cg2%m = 5
    cg2%g = 6
    cg2%name = 'grand'
    cg1 = cg2
    if (nmid /= 1) error stop
    if (cg1%b /= 1004) error stop
    if (cg1%m /= 105) error stop
    if (cg1%g /= 6) error stop
    if (cg1%name /= 'grand') error stop

    ! Structure constructor on the right-hand side.
    nbase = 0
    m1 = mid_t(12, 13)
    if (nbase /= 1) error stop
    if (last_dynamic_type /= 1) error stop
    if (m1%b /= 112) error stop
    if (m1%m /= 13) error stop
    m1 = mid_t(base_t=base_t(8), m=9)
    if (nbase /= 2) error stop
    if (m1%b /= 108) error stop
    if (m1%m /= 9) error stop
    a = child_t(22, 23, 'constructor', [7, 8])
    if (nbase /= 3) error stop
    if (a%b /= 122) error stop
    if (a%c /= 23) error stop
    if (a%name /= 'constructor') error stop
    if (size(a%arr) /= 2) error stop
    if (any(a%arr /= [7, 8])) error stop

    ! The variable is an array element, a component, a dummy argument.
    marr(2) = mid_t(14, 15)
    if (nbase /= 4) error stop
    if (marr(1)%b /= 0) error stop
    if (marr(2)%b /= 114) error stop
    if (marr(2)%m /= 15) error stop
    h%item = mid_t(16, 17)
    if (nbase /= 5) error stop
    if (h%item%b /= 116) error stop
    if (h%item%m /= 17) error stop
    call set_dummy(m3)
    if (nbase /= 6) error stop
    if (m3%b /= 118) error stop
    if (m3%m /= 19) error stop
    e1(2) = elem_child_t(24, 25, 'elem')
    if (any(e1%b /= [102, 124, 102])) error stop
    if (any(e1%c /= [20, 25, 20])) error stop
    if (e1(2)%name /= 'elem') error stop

    ! Two levels of extension: only the base type, then only the middle type
    ! defines assignment(=).
    g1 = grand_t(32, 33, 34, 'two')
    if (nbase /= 7) error stop
    if (last_dynamic_type /= 1) error stop
    if (g1%b /= 132) error stop
    if (g1%m /= 33) error stop
    if (g1%g /= 34) error stop
    if (g1%name /= 'two') error stop
    nmid = 0
    cg1 = copy_grand_t(42, 43, 44, 'middle')
    if (nmid /= 1) error stop
    if (cg1%b /= 1042) error stop
    if (cg1%m /= 143) error stop
    if (cg1%g /= 44) error stop
    if (cg1%name /= 'middle') error stop

    ! A component with a defined assignment of its own that is inherited
    ! together with the parent component.
    ninner = 0
    wc = with_inner_child_t(52, inner_t(53), 54, 55)
    if (nbase /= 8) error stop
    if (ninner /= 1) error stop
    if (wc%b /= 152) error stop
    if (wc%in%v /= 1053) error stop
    if (wc%c /= 54) error stop
    if (wc%d /= 55) error stop

    print *, a%b, m1%b, g1%b, l1%b, o1%b, i1%count, e1%b, w1%in%v, n1%c, &
        cg1%b, wc%in%v

contains

    subroutine copy_dummy(x, y)
        type(mid_t), intent(inout) :: x
        type(mid_t), intent(in) :: y
        x = y
    end subroutine

    subroutine set_dummy(x)
        type(mid_t), intent(out) :: x
        x = mid_t(18, 19)
    end subroutine

end program
