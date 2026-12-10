module operator_overloading_55_mod
    implicit none
    type :: box_t
        integer :: val
    end type
    interface operator(/)
        module procedure box_div
    end interface
contains
    function box_div(a, n) result(res)
        type(box_t), intent(in) :: a
        integer, intent(in) :: n
        type(box_t) :: res
        res%val = a%val / n
    end function
end module

program operator_overloading_55
    use operator_overloading_55_mod
    implicit none
    real(8) :: arr(2, 2), out_val
    type(box_t) :: b
    arr = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0], [2, 2])
    call compute(arr, out_val)
    if (abs(out_val - 2.0d0) > 1.0d-12) error stop 1
    b = box_t(10) / 2
    if (b%val /= 5) error stop 2
    print *, "ok"
contains
    subroutine compute(div, res)
        real(8), dimension(:,:), intent(in) :: div
        real(8), intent(out) :: res
        res = div(1, 2) - div(1, 1)
    end subroutine
end program
