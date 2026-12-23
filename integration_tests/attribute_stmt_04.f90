! The attributes of a declaration that follows a reference to its entity in an
! array bound
subroutine value_in_bound(a, n)
    implicit none
    real :: a(n)
    integer, value :: n
    a = real(n)
    n = 7
end subroutine

program attribute_stmt_04
    implicit none
    interface
        subroutine value_in_bound(a, n)
            real :: a(n)
            integer, value :: n
        end subroutine
    end interface
    integer :: n
    real :: r(3)
    n = 3
    call value_in_bound(r, n)
    if (n /= 3) error stop
    if (any(abs(r - 3.0) > 1e-6)) error stop
end program
