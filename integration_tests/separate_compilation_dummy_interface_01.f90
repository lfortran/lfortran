module separate_compilation_dummy_interface_01_actuals
    use separate_compilation_dummy_interface_01_types, only: point, npoints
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

    subroutine number(x)
        type(point), intent(inout) :: x(npoints)
        integer :: j
        do j = 1, npoints
            x(j)%a = x(j)%a + j
        end do
    end subroutine

    subroutine apply(k, h)
        integer, intent(out) :: k
        interface
            subroutine h(x)
                import :: point
                type(point), intent(inout) :: x
            end subroutine
        end interface
        type(point) :: p
        p%a = 9
        call h(p)
        k = p%a
    end subroutine
end module

program separate_compilation_dummy_interface_01
    use separate_compilation_dummy_interface_01_calls
    use separate_compilation_dummy_interface_01_actuals
    implicit none
    integer :: i

    call call_function(i, twice)
    print *, i
    if (i /= 14) error stop 1
    call call_subroutine(i, increment)
    print *, i
    if (i /= 5) error stop 2
    call call_array(i, number)
    print *, i
    if (i /= 21) error stop 3
    call call_nested(i, apply, increment)
    print *, i
    if (i /= 10) error stop 4
end program
