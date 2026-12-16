module pointer_component_array_section_01_mod
    implicit none

    type :: wrapper_t
        integer :: item
    end type wrapper_t

    type :: vec_t
        type(wrapper_t), allocatable :: elements(:)
        integer :: vsize = 0
    contains
        procedure :: data => vec_data
    end type vec_t

    type :: pair_t
        integer :: a
        integer :: b
    end type pair_t

contains

    function vec_data(this) result(res)
        class(vec_t), target, intent(in) :: this
        integer, dimension(:), pointer :: res
        res => this%elements(:this%vsize)%item
    end function vec_data

    subroutine clobber_stack()
        integer :: buf(64)
        buf = -999
        if (buf(1) == 0) print *, buf(1)
    end subroutine clobber_stack

    subroutine check_assumed_shape(arr)
        type(pair_t), target, intent(inout) :: arr(:)
        integer, pointer :: pb(:)
        pb => arr(2:4)%b
        if (size(pb) /= 3) error stop 20
        if (lbound(pb, 1) /= 1 .or. ubound(pb, 1) /= 3) error stop 21
        if (any(pb /= [20, 30, 40])) error stop 22
        pb(2) = 300
        if (arr(3)%b /= 300) error stop 23
        if (arr(1)%b /= 10 .or. arr(5)%b /= 50) error stop 24
    end subroutine check_assumed_shape

end module pointer_component_array_section_01_mod

program pointer_component_array_section_01
    use pointer_component_array_section_01_mod
    implicit none

    type(vec_t), target :: v
    type(pair_t), target :: x(5)
    integer, pointer :: p(:)
    integer :: i

    ! 1. Pointer function returning component of allocatable component section
    allocate(v%elements(5))
    do i = 1, 5
        v%elements(i)%item = i * 10
    end do
    v%vsize = 3

    p => v%data()
    call clobber_stack()
    if (size(p) /= 3) error stop 1
    if (lbound(p, 1) /= 1 .or. ubound(p, 1) /= 3) error stop 2
    if (any(p /= [10, 20, 30])) error stop 3
    p(2) = 200
    if (v%elements(2)%item /= 200) error stop 4
    if (v%elements(4)%item /= 40 .or. v%elements(5)%item /= 50) error stop 5

    ! Empty section
    v%vsize = 0
    p => v%data()
    call clobber_stack()
    if (size(p) /= 0) error stop 6

    ! 2. Multi-field fixed-size array sections: associate, positive & negative strides
    do i = 1, 5
        x(i)%a = i
        x(i)%b = i * 10
    end do

    associate (y => x(2:4)%b)
        if (size(y) /= 3) error stop 7
        if (any(y /= [20, 30, 40])) error stop 8
    end associate

    p => x(1:5:2)%b
    if (size(p) /= 3) error stop 9
    if (any(p /= [10, 30, 50])) error stop 10

    p => x(5:1:-2)%b
    if (size(p) /= 3) error stop 11
    if (any(p /= [50, 30, 10])) error stop 12

    ! 3. Assumed-shape dummy section with write-through
    call check_assumed_shape(x)

    print *, "ok"
end program pointer_component_array_section_01
