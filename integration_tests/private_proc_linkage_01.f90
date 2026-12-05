module private_proc_linkage_01_mod
    implicit none
    private
    public :: compute, scale_and_sum, box_t, operator(.combine.)

    interface scale_and_sum
        module procedure scale_and_sum_impl
    end interface

    interface operator(.combine.)
        module procedure combine_impl
    end interface

    type :: box_t
        integer :: val = 0
    contains
        procedure :: get_doubled => box_get_doubled
    end type

contains

    pure integer function private_helper(x) result(r)
        integer, intent(in) :: x
        r = x * 3 + 1
    end function

    integer function compute(x) result(r)
        integer, intent(in) :: x
        r = private_helper(x) + private_helper(x + 1)
    end function

    integer function scale_and_sum_impl(arr, factor) result(total)
        integer, intent(in) :: arr(:)
        integer, intent(in) :: factor
        integer :: i
        total = 0
        do i = 1, size(arr)
            total = total + private_helper(arr(i)) * factor
        end do
    end function

    integer function combine_impl(a, b) result(r)
        integer, intent(in) :: a, b
        r = private_helper(a) + b
    end function

    integer function box_get_doubled(self) result(r)
        class(box_t), intent(in) :: self
        r = private_helper(self%val) * 2
    end function

end module

program private_proc_linkage_01
    use private_proc_linkage_01_mod, only: compute, scale_and_sum, box_t, operator(.combine.)
    implicit none
    integer :: a(4)
    type(box_t) :: b
    integer :: r

    r = compute(5)
    if (r /= (16 + 19)) error stop

    a = [1, 2, 3, 4]
    r = scale_and_sum(a, 2)
    ! private_helper([1,2,3,4]) = [4, 7, 10, 13], sum = 34, * 2 = 68
    if (r /= 68) error stop

    r = 4 .combine. 10
    ! private_helper(4) + 10 = 13 + 10 = 23
    if (r /= 23) error stop

    b%val = 6
    r = b%get_doubled()
    ! private_helper(6) * 2 = 19 * 2 = 38
    if (r /= 38) error stop

    print *, "ok"
end program
