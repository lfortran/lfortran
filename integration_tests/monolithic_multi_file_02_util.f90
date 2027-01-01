module mmf02_util
    use mmf02_params, only: base_val
    implicit none
    integer :: counter = base_val
contains
    subroutine bump(delta)
        integer, intent(in) :: delta
        counter = counter + delta
    end subroutine bump

    integer function peek() result(r)
        r = counter
    end function peek

    integer function dead_helper(x) result(r)
        integer, intent(in) :: x
        r = x * 100 + base_val
    end function dead_helper

    integer function sum_vec(a) result(s)
        integer, intent(in) :: a(:)
        integer :: i
        s = 0
        do i = 1, size(a)
            s = s + a(i)
        end do
    end function sum_vec
end module mmf02_util
