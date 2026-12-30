module mangle_underscore_external_08_mod
    implicit none
    abstract interface
        real function integrand_func(x)
            real, intent(in) :: x
        end function integrand_func
    end interface
contains
    subroutine outer(f, a, res)
        procedure(integrand_func) :: f
        real, dimension(:), intent(in) :: a
        real, intent(out) :: res
        call inner(res)
    contains
        subroutine inner(r)
            real, intent(out) :: r
            r = f(a(1)) + f(a(size(a)))
        end subroutine inner
    end subroutine outer
end module mangle_underscore_external_08_mod

program mangle_underscore_external_08
    use mangle_underscore_external_08_mod
    implicit none
    real :: a(3) = [1.0, 2.0, 3.0]
    real :: r
    call outer(g, a, r)
    if (abs(r - 6.0) > 1e-6) error stop
contains
    real function g(x)
        real, intent(in) :: x
        g = x + 1.0
    end function g
end program mangle_underscore_external_08
