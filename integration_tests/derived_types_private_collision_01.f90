module dt_priv_coll_m1
    implicit none
    private
    public :: map1

    type :: node
        integer :: id = 11
    end type

    type :: inner
        class(node), allocatable :: root
        integer :: val = 10
    contains
        procedure :: tag => inner_tag_m1
    end type

    type :: map1
        type(inner) :: tree = inner()
    end type

contains

    integer function inner_tag_m1(this) result(r)
        class(inner), intent(in) :: this
        r = this%val + 1
    end function

end module dt_priv_coll_m1

module dt_priv_coll_m2
    implicit none
    private
    public :: map2

    type :: node
        real :: weight = 2.5
    end type

    type :: inner
        class(node), allocatable :: root
        real :: val = 20.5
    contains
        procedure :: tag => inner_tag_m2
    end type

    type :: map2
        type(inner) :: tree = inner()
    end type

contains

    integer function inner_tag_m2(this) result(r)
        class(inner), intent(in) :: this
        r = int(this%val) + 2
    end function

end module dt_priv_coll_m2

module dt_priv_coll_m3
    use dt_priv_coll_m1, only: map1
    use dt_priv_coll_m2, only: map2
    implicit none

    type :: holder_t
        type(map2) :: registry
    end type

contains

    function make_holder() result(h)
        type(holder_t) :: h
        type(map1) :: a
        if (allocated(a%tree%root)) error stop 1
        if (a%tree%val /= 10) error stop 2
        if (a%tree%tag() /= 11) error stop 3
        h = holder_t(map2())
        if (allocated(h%registry%tree%root)) deallocate(h%registry%tree%root)
        if (abs(h%registry%tree%val - 20.5) > 1.0e-5) error stop 4
        if (h%registry%tree%tag() /= 22) error stop 5
    end function

end module dt_priv_coll_m3

program derived_types_private_collision_01
    use dt_priv_coll_m3, only: holder_t, make_holder
    implicit none
    type(holder_t) :: h
    h = make_holder()
    if (abs(h%registry%tree%val - 20.5) > 1.0e-5) error stop 6
    if (h%registry%tree%tag() /= 22) error stop 7
    print *, "ok"
end program derived_types_private_collision_01
