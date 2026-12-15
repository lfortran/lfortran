! Ordered comparisons (<, <=, >, >=) are not defined for intrinsic complex
! operands (F2018 10.1.5.5.1), while ==, /=, and user-defined operator(<) are.
module complex_ordered_comparison_01_m
    implicit none
    interface operator(<)
        module procedure cmplx_lt
    end interface
contains
    logical function cmplx_lt(x, y)
        complex, intent(in) :: x, y
        cmplx_lt = abs(x) < abs(y)
    end function cmplx_lt
end module complex_ordered_comparison_01_m

program complex_ordered_comparison_01
    implicit none
    call test_intrinsic()
    call test_overloaded()
contains
    subroutine test_intrinsic()
        complex :: a, b
        complex :: arr_a(2), arr_b(2)
        logical :: ok
        a = (1.0, 2.0)
        b = (3.0, 4.0)
        arr_a = [(1.0, 2.0), (3.0, 4.0)]
        arr_b = [(2.0, 1.0), (4.0, 3.0)]

        ! Valid intrinsic complex comparisons
        ok = (a == b) .or. (a /= b) .or. (a == 1.0) .or. (1 /= b)

        ! Invalid ordered comparisons on complex operands
        print *, a < b
        print *, a <= b
        print *, a > b
        print *, a >= b
        print *, a <= 1.0
        print *, 1 > b
        print *, arr_a < arr_b
        print *, (1.0, 2.0) < (3.0, 4.0)
    end subroutine test_intrinsic

    subroutine test_overloaded()
        use complex_ordered_comparison_01_m, only: operator(<)
        complex :: a, b
        logical :: ok
        a = (1.0, 2.0)
        b = (3.0, 4.0)

        ! Valid: user-defined operator(<) on complex
        ok = a < b

        ! Still invalid: > is not overloaded
        print *, a > b
    end subroutine test_overloaded
end program complex_ordered_comparison_01
