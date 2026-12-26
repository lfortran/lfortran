program global_init_12
    implicit none
    interface
        subroutine global_init_12_check(step)
            integer, intent(in) :: step
        end subroutine global_init_12_check
    end interface

    call global_init_12_check(1)
    call global_init_12_check(2)
    print *, "ok"
end program global_init_12
