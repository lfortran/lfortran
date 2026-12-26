! The parent component of an object that is a scalar pointer or allocatable
! component.
module parent_component_pointer_01_mod
    implicit none
    type :: root_t
        integer :: k = 0
        integer, allocatable :: w(:)
    end type
    type, extends(root_t) :: middle_t
        real :: x = 0
    end type
    type, extends(middle_t) :: node_t
        type(node_t), pointer :: next => null()
    end type
    type :: queue_t
        type(node_t), pointer :: first => null()
        type(node_t), allocatable :: spare
        type(node_t) :: inner
    end type
contains
    function first_root(q) result(r)
        class(queue_t), intent(in) :: q
        type(root_t), pointer :: r
        r => q%first%root_t
    end function

    integer function key(r)
        class(root_t), intent(in) :: r
        key = r%k
    end function

    integer function exact_key(r)
        type(root_t), intent(in) :: r
        exact_key = r%k + size(r%w)
    end function
end module

program parent_component_pointer_01
    use parent_component_pointer_01_mod
    implicit none
    type(queue_t), target :: q
    type(root_t), pointer :: r
    type(middle_t), pointer :: m
    type(root_t) :: copy
    integer :: i

    allocate(q%first)
    q%first%k = 11
    q%first%x = 1.5
    allocate(q%first%w(2))
    q%first%w = [3, 4]
    allocate(q%first%next)
    q%first%next%k = 22
    allocate(q%first%next%w(3))

    r => first_root(q)
    if (r%k /= 11 .or. sum(r%w) /= 7) error stop 1
    m => q%first%middle_t
    if (abs(m%x - 1.5) > 1e-6) error stop 2
    r => q%first%middle_t%root_t
    r%k = 12
    if (q%first%k /= 12) error stop 3
    r => q%first%next%root_t
    if (r%k /= 22) error stop 4

    copy = q%first%root_t
    if (copy%k /= 12 .or. size(copy%w) /= 2) error stop 5
    if (key(q%first%root_t) /= 12) error stop 6
    if (exact_key(q%first%root_t) /= 14) error stop 7
    if (exact_key(q%first%next%middle_t%root_t) /= 25) error stop 8
    q%first%root_t%k = 13
    if (q%first%k /= 13) error stop 9
    q%first%next%root_t = copy
    if (q%first%next%k /= 12 .or. sum(q%first%next%w) /= 7) error stop 10

    allocate(q%spare)
    q%spare%root_t = copy
    if (q%spare%k /= 12 .or. sum(q%spare%w) /= 7) error stop 11
    i = exact_key(q%spare%root_t)
    if (i /= 14) error stop 12

    q%inner%root_t = copy
    r => q%inner%root_t
    if (r%k /= 12 .or. sum(r%w) /= 7) error stop 13

    deallocate(q%first%next)
    deallocate(q%first)
    print *, "ok"
end program
