! The VALUE statement, before and after the type declaration of its entity
module attribute_stmt_03_mod
    use iso_c_binding, only: c_int
contains
    subroutine value_before(n, o)
        integer, intent(out) :: n
        value :: o
        integer o
        n = o
        o = 77
    end subroutine

    subroutine value_after(n, o, x)
        implicit none
        integer, intent(out) :: n
        integer, optional :: o
        real :: x
        value o, x
        n = int(x)
        x = 0
        if (present(o)) n = n + o
    end subroutine

    integer(c_int) function value_bind_c(o) bind(c)
        value o
        integer(c_int) o
        value_bind_c = o + 1
        o = 77
    end function
end module

program attribute_stmt_03
    use attribute_stmt_03_mod
    implicit none
    integer :: n, k
    integer(c_int) :: j
    real :: x
    k = 3
    x = 2
    j = 4
    call value_before(n, k)
    if (n /= 3 .or. k /= 3) error stop
    call value_after(n, x=x)
    if (n /= 2 .or. abs(x - 2) > 1e-6) error stop
    call value_after(n, k, x)
    if (n /= 5 .or. k /= 3) error stop
    if (value_bind_c(j) /= 5) error stop
    if (j /= 4) error stop
end program
