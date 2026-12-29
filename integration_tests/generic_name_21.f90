! A procedure and a generic interface of the same name that includes it are use
! associated from different modules, in any order
module generic_name_21_m
    implicit none
contains
    integer function apply(g, x)
        interface
            integer function g(x)
                integer, intent(in) :: x
            end function
        end interface
        integer, intent(in) :: x
        apply = g(x)
    end function

    subroutine procedure_first()
        use generic_name_21_a
        use generic_name_21_b
        integer :: i
        real :: r
        call s(i)
        call s(r)
        if (i /= 1 .or. nint(r) /= 2) error stop
        if (f(1) /= 2 .or. f(1.0) /= 101) error stop
        if (apply(f, 5) /= 6) error stop
    end subroutine

    subroutine generic_first()
        use generic_name_21_b
        use generic_name_21_a
        integer :: i
        real :: r
        call s(i)
        call s(r)
        if (i /= 1 .or. nint(r) /= 2) error stop
        if (f(1) /= 2 .or. f(1.0) /= 101) error stop
        if (apply(f, 5) /= 6) error stop
    end subroutine

    subroutine procedure_first_only()
        use generic_name_21_a, only: f, s
        use generic_name_21_b
        integer :: i
        real :: r
        call s(i)
        call s(r)
        if (i /= 1 .or. nint(r) /= 2) error stop
        if (f(1) /= 2 .or. f(1.0) /= 101) error stop
    end subroutine

    subroutine generic_first_only()
        use generic_name_21_b, only: f, s
        use generic_name_21_a, only: f, s
        integer :: i
        real :: r
        call s(i)
        call s(r)
        if (i /= 1 .or. nint(r) /= 2) error stop
        if (f(1) /= 2 .or. f(1.0) /= 101) error stop
        if (apply(f, 5) /= 6) error stop
    end subroutine

    subroutine renamed()
        use generic_name_21_b, only: g => f
        use generic_name_21_a, only: g => f
        if (g(1) /= 2 .or. g(1.0) /= 101) error stop
    end subroutine

    subroutine two_generics()
        use generic_name_21_a
        use generic_name_21_b
        use generic_name_21_c
        if (f(1) /= 2 .or. f(1.0) /= 101 .or. f(.true.) /= 1000) error stop
    end subroutine

    subroutine passed_on()
        use generic_name_21_a
        use generic_name_21_d
        if (f(1) /= 2 .or. f(1.0) /= 101) error stop
    end subroutine

    subroutine procedure_needed()
        use generic_name_21_procedures
        use generic_name_21_generic_only
        type(bound) :: b
        type(bound_b) :: bb
        class(base), allocatable :: e
        type(component) :: c
        if (b%q(1) /= 2 .or. b%f(2) /= 3) error stop
        if (b%any(3) /= 4 .or. b%any(1.0) /= 101) error stop
        if (bb%q(4) /= 5) error stop
        allocate(extension :: e)
        if (e%q(5) /= 6) error stop
        if (c%p(6) /= 7) error stop
        if (g(1) /= 2 .or. h(2) /= 3 .or. h(2.0) /= 102) error stop
        if (k(7) /= 8) error stop
        if (.f. 8 /= 9) error stop
        if (f(1) /= 2 .or. f(1.0) /= 101) error stop
    end subroutine

    subroutine other_name()
        use generic_name_21_a
        use generic_name_21_other_name
        procedure(f), pointer :: p
        if (f(1) /= 2 .or. f("abc") /= 3) error stop
        if (apply(f, 5) /= 6) error stop
        p => f
        if (p(6) /= 7) error stop
    end subroutine

    subroutine other_name_first()
        use generic_name_21_other_name, only: f
        use generic_name_21_a, only: f
        if (f(1) /= 2 .or. f("abc") /= 3) error stop
    end subroutine

    ! A generic interface that does not include the procedure: the name is not
    ! referenced, so this is valid
    subroutine unrelated()
        use generic_name_21_c, only: f
        use generic_name_21_a, only: f, s
        integer :: i
        call s(i)
        if (i /= 1) error stop
    end subroutine
end module

program generic_name_21
    use generic_name_21_a
    use generic_name_21_b
    use generic_name_21_m
    implicit none
    if (f(1) /= 2 .or. f(1.0) /= 101) error stop
    call procedure_first()
    call generic_first()
    call procedure_first_only()
    call generic_first_only()
    call renamed()
    call two_generics()
    call passed_on()
    call procedure_needed()
    call other_name()
    call other_name_first()
    call unrelated()
end program
