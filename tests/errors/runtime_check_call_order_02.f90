program runtime_check_call_order_02
    integer, allocatable :: a(:)
    allocate(a(3))
    a = [10, 20, 30]
    ! shrink leaves a with one element. The check has to see that size,
    ! not the size a had at the start of the statement.
    call show(shrink(a), a(2))
contains
    integer function shrink(x)
        integer, allocatable, intent(inout) :: x(:)
        deallocate(x)
        allocate(x(1))
        x(1) = 7
        shrink = 1
    end function

    subroutine show(k, m)
        integer, intent(in) :: k, m
        print *, k, m
    end subroutine
end program
