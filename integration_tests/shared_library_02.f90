! A program and a shared library it is linked with both contain a module. The
! program defines the variables that both use, and each of them has code that
! initializes the variables at startup.
program shared_library_02
    use shared_library_02_mod
    implicit none
    interface
        subroutine shared_library_02_check(changed)
            integer, intent(in) :: changed
        end subroutine
    end interface
    if (any(x%k /= 7)) error stop 11
    if (x(1)%s /= "abc" .or. x(2)%s /= "abc") error stop 12
    if (y%k /= 4 .or. y%s /= "dflt") error stop 13
    if (any(a /= 5)) error stop 14
    if (any(d(:2) /= 0) .or. any(d(3:) /= 3)) error stop 15
    call shared_library_02_check(0)
    x%k = x%k + 1
    a = a + 1
    d = d + 1
    call shared_library_02_check(1)
end program
