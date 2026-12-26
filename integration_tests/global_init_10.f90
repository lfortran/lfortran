program global_init_10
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
