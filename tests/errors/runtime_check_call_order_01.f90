program runtime_check_call_order_01
    integer :: i
    integer :: a(3)
    a = [10, 20, 30]
    i = 1
    ! set_i stores 0 into i. The element is evaluated after that call, so the
    ! check has to see 0 and not the value i had at the start of the statement.
    call show(set_i(i), a(i))
contains
    integer function set_i(n)
        integer, intent(inout) :: n
        n = 0
        set_i = 1
    end function

    subroutine show(k, m)
        integer, intent(in) :: k, m
        print *, k, m
    end subroutine
end program
