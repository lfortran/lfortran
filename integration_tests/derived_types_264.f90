module dt264_types
    implicit none

    type :: t1
        real :: x = 1.0
    end type t1

    type :: t2
        type(t1), pointer :: a => null(), b => null()
    end type t2

    type :: t3
        type(t2), pointer :: a => null(), b => null()
    end type t3

    type :: t4
        type(t3), pointer :: a => null(), b => null()
    end type t4

    type :: t5
        type(t4), pointer :: a => null(), b => null()
    end type t5

    type :: t6
        type(t5), pointer :: a => null(), b => null()
    end type t6

    type :: t7
        type(t6), pointer :: a => null(), b => null()
    end type t7

    type :: t8
        type(t7), pointer :: a => null(), b => null()
    end type t8

    type :: t9
        type(t8), pointer :: a => null(), b => null()
    end type t9

    type :: t10
        type(t9), pointer :: a => null(), b => null()
    end type t10

    ! A component that is an array of a derived type, and a component of the
    ! type's own type through a pointer.
    type :: node
        type(node), pointer :: next => null()
        type(t1), allocatable :: kids(:)
    end type node
end module dt264_types

module dt264_user
    use dt264_types, only: t10
    implicit none
contains
    subroutine s(v)
        type(t10), intent(in) :: v
        if (.not. associated(v%a)) error stop 11
        if (associated(v%b)) error stop 12
    end subroutine s
end module dt264_user

program derived_types_264
    ! Depth-10, width-2 pointer components must not store an expanded copy of
    ! the component tree in each .mod file (#19495). The companion test
    ! derived_types_264_mod_size checks the LFortran module files.
    use dt264_types, only: t1, t9, t10, node
    use dt264_user, only: s
    implicit none

    type(t10) :: v
    type(t9), target :: w
    type(t1) :: fresh
    type(t1), target :: leaf
    type(node) :: n
    type(node), target :: n2

    if (fresh%x /= 1.0) error stop 1
    leaf%x = 4.0
    v%a => w
    if (.not. associated(v%a)) error stop 2
    if (associated(v%b)) error stop 3
    call s(v)

    if (associated(n%next)) error stop 4
    allocate(n%kids(2))
    n%kids(1)%x = 4.0
    n%kids(2)%x = fresh%x
    n%next => n2
    if (.not. associated(n%next)) error stop 5
    if (associated(n2%next)) error stop 6
    if (size(n%kids) /= 2) error stop 7
    if (n%kids(1)%x /= 4.0) error stop 8
    if (n%kids(2)%x /= 1.0) error stop 9
    if (leaf%x /= 4.0) error stop 10
end program derived_types_264
