! A name that refers to a generic interface designates the specific procedure of
! the same name as an instantiation argument and as the interface of a deferred
! procedure
module template_generic_name_01_a
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        f = x + 1
    end function
end module

module template_generic_name_01_b
    use template_generic_name_01_a, only: f
    implicit none
    interface f
        module procedure f, f_real
    end interface
contains
    pure integer function f_real(x)
        real, intent(in) :: x
        f_real = 100 + nint(x)
    end function
end module

module template_generic_name_01_t
    use template_generic_name_01_b
    implicit none
    template tmpl {fn}
        deferred procedure(f) :: fn
    contains
        pure integer function go(x)
            integer, intent(in) :: x
            go = fn(x)*10
        end function
    end template
end module

program template_generic_name_01
    use template_generic_name_01_b
    use template_generic_name_01_t
    implicit none
    instantiate tmpl {f}, only: g => go
    if (g(1) /= 20) error stop
end program
