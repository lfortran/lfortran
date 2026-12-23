! The name of a generic interface designates its specific procedure of the same
! name, also if other specific procedures are the names of generic interfaces
! themselves, and if the procedure comes from a module without the interface.
module generic_name_20_a
    implicit none
contains
    integer function f(x)
        integer, intent(in) :: x
        f = x + 1
    end function
end module

module generic_name_20_b
    use generic_name_20_a
    implicit none
    interface f1
        module procedure f1
    end interface
    interface f
        module procedure f1, f
    end interface
    interface g
        module procedure g, f1
    end interface
contains
    integer function f1(x)
        real, intent(in) :: x
        f1 = int(x) + 1000
    end function
    integer function g(x)
        integer, intent(in) :: x
        g = x + 20
    end function
    integer function apply(p, x)
        interface
            integer function p(x)
                integer, intent(in) :: x
            end function
        end interface
        integer, intent(in) :: x
        apply = p(x)
    end function
    integer function apply_real(p, x)
        interface
            integer function p(x)
                real, intent(in) :: x
            end function
        end interface
        real, intent(in) :: x
        apply_real = p(x)
    end function
    subroutine inside()
        if (apply(f, 1) /= 2) error stop 1
        if (apply(g, 1) /= 21) error stop 2
        if (apply_real(f1, 1.0) /= 1001) error stop 3
    end subroutine
end module

module generic_name_20_c
    use generic_name_20_b, only: k => f
    implicit none
end module

program generic_name_20
    use generic_name_20_b
    use generic_name_20_c
    implicit none
    call inside()
    if (apply(f, 1) /= 2) error stop 4
    if (apply(g, 1) /= 21) error stop 5
    if (apply_real(f1, 1.0) /= 1001) error stop 6
    if (apply(k, 2) /= 3) error stop 7
    if (f(1) /= 2 .or. f(1.0) /= 1001) error stop 8
    if (g(1) /= 21 .or. g(1.0) /= 1001) error stop 9
    if (k(1) /= 2 .or. k(1.0) /= 1001) error stop 10
    print *, "ok"
end program
