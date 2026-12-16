! External functions with an implicit interface whose result is of derived
! type, declared with `type(t), external :: f`, with a separate EXTERNAL
! statement, or only with a type declaration statement, also as (optional)
! dummy procedures that procedures with an explicit interface are passed to.

! Defined in the same file as its references
function make_suite_n(n) result(suite)
    use implicit_interface_124_m, only: test_suite
    implicit none
    integer, intent(in) :: n
    type(test_suite) :: suite
    suite%n = n
end function make_suite_n

subroutine external_dummy(f, n)
    use implicit_interface_124_m, only: test_suite
    implicit none
    type(test_suite), external :: f
    integer, intent(out) :: n
    type(test_suite) :: suite
    suite = f()
    n = suite%n
end subroutine external_dummy

subroutine typed_dummy(f, n)
    use implicit_interface_124_m, only: test_suite
    implicit none
    type(test_suite) :: f
    integer, intent(out) :: n
    type(test_suite) :: suite
    suite = f()
    n = suite%n
end subroutine typed_dummy

subroutine external_then_type(n)
    use implicit_interface_124_m, only: test_suite
    implicit none
    integer, intent(out) :: n
    external :: make_suite_n
    type(test_suite) :: make_suite_n
    type(test_suite) :: suite
    suite = make_suite_n(7)
    n = suite%n
end subroutine external_then_type

subroutine type_then_external(n)
    use implicit_interface_124_m, only: test_suite
    implicit none
    integer, intent(out) :: n
    type(test_suite) :: make_suite_n
    external :: make_suite_n
    type(test_suite) :: suite
    suite = make_suite_n(9)
    n = suite%n
end subroutine type_then_external

! `make_suite_n` is implicitly typed until its type is declared
subroutine implicit_then_type(k)
    use implicit_interface_124_m, only: test_suite
    integer, intent(out) :: k
    external :: make_suite_n
    type(test_suite) :: make_suite_n
    type(test_suite) :: suite
    suite = make_suite_n(11)
    k = suite%n
end subroutine implicit_then_type

subroutine type_only(n)
    use implicit_interface_124_m, only: test_suite
    implicit none
    integer, intent(out) :: n
    type(test_suite) :: make_suite, make_suite_n
    type(test_suite) :: suite
    suite = make_suite()
    n = suite%n
    block
        type(test_suite) :: other
        other = make_suite_n(3)
        n = n + other%n
    end block
end subroutine type_only

! Dummy procedures of procedures with an explicit interface. The derived type
! is accessible only in the procedures, not where their interfaces are.
module implicit_interface_124_dummy_m
contains

    function module_make() result(suite)
        use implicit_interface_124_m, only: test_suite
        implicit none
        type(test_suite) :: suite
        suite%n = 21
    end function module_make

    integer function external_dummy_explicit(f) result(n)
        use implicit_interface_124_m, only: test_suite
        implicit none
        type(test_suite), external :: f
        type(test_suite) :: suite
        suite = f()
        n = suite%n
    end function external_dummy_explicit

    integer function optional_dummy(f) result(n)
        use implicit_interface_124_m, only: test_suite
        implicit none
        type(test_suite), external, optional :: f
        type(test_suite) :: suite
        n = -1
        if (present(f)) then
            suite = f()
            n = suite%n
        end if
    end function optional_dummy

    ! `f` is implicitly typed until its type is declared
    integer function optional_then_type(f) result(n)
        use implicit_interface_124_m, only: test_suite
        optional :: f
        external :: f
        type(test_suite) :: f
        type(test_suite) :: suite
        n = -1
        if (present(f)) then
            suite = f()
            n = suite%n
        end if
    end function optional_then_type

    integer function external_optional_then_type(f) result(n)
        use implicit_interface_124_m, only: test_suite
        external :: f
        optional :: f
        type(test_suite) :: f
        type(test_suite) :: suite
        n = -1
        if (present(f)) then
            suite = f()
            n = suite%n
        end if
    end function external_optional_then_type

end module implicit_interface_124_dummy_m

program implicit_interface_124
    use implicit_interface_124_m, only: test_suite, runner
    use implicit_interface_124_dummy_m, only: module_make, &
        external_dummy_explicit, optional_dummy, optional_then_type, &
        external_optional_then_type
    implicit none
    type(test_suite), external :: make_suite, make_suite_n
    external :: external_dummy, typed_dummy
    external :: external_then_type, type_then_external, implicit_then_type
    external :: type_only
    type(test_suite) :: suite
    type(runner) :: r
    integer :: n

    suite = make_suite()
    if (suite%n /= 42) error stop
    suite = make_suite_n(5)
    if (suite%n /= 5) error stop

    call take(make_suite(), 42)
    call take(make_suite_n(6), 6)

    call r%add_test(make_suite())
    call r%add_test(make_suite_n(8))
    if (r%total /= 50) error stop

    n = 0
    call external_dummy(make_suite, n)
    if (n /= 42) error stop

    n = 0
    call typed_dummy(make_suite, n)
    if (n /= 42) error stop

    n = 0
    call external_then_type(n)
    if (n /= 7) error stop

    n = 0
    call type_then_external(n)
    if (n /= 9) error stop

    n = 0
    call implicit_then_type(n)
    if (n /= 11) error stop

    n = 0
    call type_only(n)
    if (n /= 45) error stop

    if (external_dummy_explicit(make_suite) /= 42) error stop
    if (external_dummy_explicit(module_make) /= 21) error stop
    if (external_dummy_explicit(internal_make) /= 13) error stop

    if (optional_dummy() /= -1) error stop
    if (optional_dummy(make_suite) /= 42) error stop
    if (optional_dummy(module_make) /= 21) error stop
    if (optional_then_type() /= -1) error stop
    if (optional_then_type(make_suite) /= 42) error stop
    if (external_optional_then_type() /= -1) error stop
    if (external_optional_then_type(make_suite) /= 42) error stop

    print *, "ok"

contains

    function internal_make() result(made)
        type(test_suite) :: made
        made%n = 13
    end function internal_make

    subroutine take(other, expected)
        class(test_suite), intent(in) :: other
        integer, intent(in) :: expected
        if (other%n /= expected) error stop
    end subroutine take

end program implicit_interface_124
