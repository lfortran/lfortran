! The modules are initialized through the main program, which uses them, with
! names that the mangling options change.
program global_init_10
    use global_init_10_m
    use global_init_10_m2
    implicit none
    interface
        subroutine global_init_10_check(step)
            integer, intent(in) :: step
        end subroutine global_init_10_check
    end interface

    call global_init_10_check(1)
    call global_init_10_check(2)
    print *, "ok"
end program global_init_10
