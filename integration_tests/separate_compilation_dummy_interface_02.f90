module separate_compilation_dummy_interface_02_actuals
    use separate_compilation_dummy_interface_02_types, only: point
    implicit none
contains
    function twice(n) result(x)
        integer, intent(in) :: n
        type(point) :: x
        x%a = 2*n
    end function

    subroutine increment(x)
        type(point), intent(inout) :: x
        x%a = x%a + 1
    end subroutine
end module

program separate_compilation_dummy_interface_02
    use separate_compilation_dummy_interface_02_calls
    use separate_compilation_dummy_interface_02_actuals
    implicit none
    integer :: i

    call call_function(i)
    print *, i
    if (i /= 4) error stop 1
    call call_function(i, twice)
    print *, i
    if (i /= 14) error stop 2
    call call_subroutine(i)
    print *, i
    if (i /= 4) error stop 3
    call call_subroutine(i, increment)
    print *, i
    if (i /= 5) error stop 4
end program
