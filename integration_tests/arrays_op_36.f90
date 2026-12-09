module arrays_op_36_grid
    implicit none
    type :: grid_t
        integer :: nz = 3
    end type grid_t
    type(grid_t) :: gr
end module arrays_op_36_grid

module arrays_op_36_pdf
    implicit none
contains
    subroutine driver(x, y)
        use arrays_op_36_grid, only: gr
        implicit none
        real, dimension(gr%nz), intent(in) :: x
        real, dimension(gr%nz), intent(out) :: y
        y = calc_func(x)
    end subroutine driver

    function calc_func(x) result(res)
        use arrays_op_36_grid, only: gr
        implicit none
        real, dimension(gr%nz), intent(in) :: x
        real, dimension(gr%nz) :: res
        res = x * 3.0
    end function calc_func
end module arrays_op_36_pdf

program arrays_op_36
    use arrays_op_36_grid, only: gr
    use arrays_op_36_pdf, only: driver
    implicit none
    real :: x(3), y(3)
    gr%nz = 3
    x = [1.0, 2.0, 3.0]
    call driver(x, y)
    print *, y
    if (any(abs(y - [3.0, 6.0, 9.0]) > 1.0e-6)) error stop
end program arrays_op_36
