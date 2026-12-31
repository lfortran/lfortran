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
    if (any(d(:2) /= 0) .or. any(d(3:) /= 3)) error stop 11
    call shared_library_02_check(0)
    d = d + 1
    call shared_library_02_check(1)
end program
