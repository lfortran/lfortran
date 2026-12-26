! The main program does not use the modules in the shared library.
program global_init_19
    implicit none
    interface
        subroutine global_init_19_check(step)
            integer, intent(in) :: step
        end subroutine global_init_19_check
    end interface

    call global_init_19_check(0)
    call global_init_19_check(1)
    print *, "ok"
end program global_init_19
