module select_type_73_mod
    implicit none
    type :: shape_t
        real(8), allocatable :: pts(:)
    contains
        procedure :: scaled => shape_scaled
    end type
contains
    function shape_scaled(this, factor) result(res)
        class(shape_t), intent(in) :: this
        real(8), intent(in) :: factor
        type(shape_t) :: res
        if (.not. allocated(this%pts)) error stop 10
        allocate(res%pts(size(this%pts)))
        res%pts = this%pts * factor
    end function
end module

program select_type_73
    use select_type_73_mod, only: shape_t
    implicit none
    class(*), allocatable :: geom
    type(shape_t) :: init

    allocate(init%pts(3))
    init%pts = [1.0d0, 2.0d0, 3.0d0]
    allocate(geom, source=init)

    select type (geom)
    type is (shape_t)
        geom = geom%scaled(2.0d0)
    end select

    select type (geom)
    type is (shape_t)
        if (.not. allocated(geom%pts)) error stop 1
        if (any(abs(geom%pts - [2.0d0, 4.0d0, 6.0d0]) > 1.0d-14)) error stop 2
    class default
        error stop 3
    end select
    print *, "ok"
end program
