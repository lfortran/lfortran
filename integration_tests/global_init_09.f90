! Main program that does not `use` `global_init_09_m` or `global_init_09_m2`:
! under --separate-compilation, each module's own object file must still
! initialize its globals before user code executes.
program global_init_09
    implicit none
    interface
        subroutine global_init_09_check(step)
            integer, intent(in) :: step
        end subroutine global_init_09_check
    end interface

    call global_init_09_check(1)
    call global_init_09_check(2)
    print *, "ok"
end program global_init_09
