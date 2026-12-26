module pointer_inherited_component_01_mod
    implicit none
    ! An inherited component has the index that it has in the type that declares
    ! it. The extensions have components of other types at the same index.
    type :: vessel_t
        integer(1) :: flag = 1
        real(8) :: load = 0
        integer :: code = 0
        integer(2) :: crew = 0
    end type
    type, extends(vessel_t) :: ferry_t
        real(8) :: speed = -1
        real(4) :: fare(3) = -2
    end type
    type, extends(ferry_t) :: night_ferry_t
        integer(8) :: cabins = -3
    end type
    type, extends(night_ferry_t) :: ice_ferry_t
        real(4) :: hull = -4
        logical :: icy = .true.
    end type
    type :: port_t
        integer :: berths = 0
        type(night_ferry_t) :: moored(4)
        type(night_ferry_t), allocatable :: expected(:)
    end type
    type :: view_t
        integer :: id = 0
        integer, pointer :: codes(:) => null()
    end type
contains
    subroutine check_and_double(codes, expected)
        integer, pointer, intent(in) :: codes(:)
        integer, intent(in) :: expected(:)
        if (size(codes) /= size(expected)) error stop 101
        if (any(codes /= expected)) error stop 102
        codes = 2*codes
    end subroutine

    function loads_of(fleet) result(p)
        type(ice_ferry_t), target, intent(in) :: fleet(:)
        real(8), pointer :: p(:)
        p => fleet%load
    end function
end module

program pointer_inherited_component_01
    use pointer_inherited_component_01_mod
    implicit none
    type(ferry_t), target :: one(3)
    type(night_ferry_t), target :: two(0:3)
    type(ice_ferry_t), target :: three(5)
    type(ice_ferry_t), allocatable, target :: heap(:)
    type(ferry_t), pointer :: every_other(:)
    type(port_t), target :: ports(2)
    type(view_t) :: view
    real(8), pointer :: load(:), speed(:)
    integer, pointer :: code(:)
    integer(2), pointer :: crew(:)
    integer(1), pointer :: flag(:)
    integer(8), pointer :: cabins(:)
    integer :: i

    ! One level, all components of the parent type
    do i = 1, 3
        one(i)%flag = int(10 + i, 1)
        one(i)%load = 0.5d0*i
        one(i)%code = 100*i
        one(i)%crew = int(7*i, 2)
    end do
    flag => one%flag
    load => one%load
    code => one%code
    crew => one%crew
    if (any(flag /= [11_1, 12_1, 13_1])) error stop 1
    if (any(load /= [0.5d0, 1.0d0, 1.5d0])) error stop 2
    if (any(code /= [100, 200, 300])) error stop 3
    if (any(crew /= [7_2, 14_2, 21_2])) error stop 4
    load(2) = 8
    code(3) = -5
    if (one(2)%load /= 8 .or. one(3)%code /= -5) error stop 5
    if (any(one%speed /= -1) .or. one(1)%fare(1) /= -2) error stop 6

    ! Two levels, components of the parent and of its parent, lower bound 0
    do i = 0, 3
        two(i)%code = i
        two(i)%speed = 10*i
        two(i)%cabins = 20*i
    end do
    code => two%code
    speed => two%speed
    cabins => two%cabins
    if (lbound(code, 1) /= 1 .or. ubound(code, 1) /= 4) error stop 7
    if (any(code /= [0, 1, 2, 3])) error stop 8
    if (any(speed /= [0, 10, 20, 30])) error stop 9
    if (any(cabins /= [0, 20, 40, 60])) error stop 10

    ! Three levels and sections
    do i = 1, 5
        three(i)%load = i
        three(i)%code = 10 + i
        three(i)%speed = 20 + i
        three(i)%cabins = 30 + i
    end do
    load => three(2:5:2)%load
    code => three(5:1:-2)%code
    speed => three(4:)%speed
    cabins => three(:3)%cabins
    if (size(load) /= 2 .or. any(load /= [2, 4])) error stop 11
    if (size(code) /= 3 .or. any(code /= [15, 13, 11])) error stop 12
    if (size(speed) /= 2 .or. any(speed /= [24, 25])) error stop 13
    if (size(cabins) /= 3 .or. any(cabins /= [31, 32, 33])) error stop 14
    load => loads_of(three)
    if (any(load /= [1, 2, 3, 4, 5])) error stop 15

    ! Allocatable and pointer arrays
    allocate(heap(3))
    heap%code = [4, 5, 6]
    code => heap%code
    if (any(code /= [4, 5, 6])) error stop 16
    every_other => one(3:1:-2)
    crew => every_other%crew
    if (size(crew) /= 2 .or. any(crew /= [21, 7])) error stop 17

    ! An array that is a component
    allocate(ports(2)%expected(3))
    do i = 1, 4
        ports(2)%moored(i)%load = 3*i
    end do
    ports(2)%expected%code = [71, 72, 73]
    load => ports(2)%moored%load
    code => ports(2)%expected(3:2:-1)%code
    if (any(load /= [3, 6, 9, 12])) error stop 18
    if (size(code) /= 2 .or. any(code /= [73, 72])) error stop 19

    ! A pointer dummy, a pointer component and ASSOCIATE
    code => three%code
    call check_and_double(code, [11, 12, 13, 14, 15])
    if (any(three%code /= [22, 24, 26, 28, 30])) error stop 20
    view = view_t(1, three%code)
    if (any(view%codes /= [22, 24, 26, 28, 30])) error stop 21
    view%codes => three(1:2)%code
    if (size(view%codes) /= 2 .or. any(view%codes /= [22, 24])) error stop 22
    associate (hours => three(2:4)%crew)
        hours = 9_2
    end associate
    if (any(three%crew /= [0, 9, 9, 9, 0])) error stop 23
    if (any(three%hull /= -4) .or. .not. all(three%icy)) error stop 24
    print *, "ok"
end program
