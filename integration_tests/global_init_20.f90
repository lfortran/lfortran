! Initial targets whose storage is set up at startup, in a module that is linked
! after the one that refers to them.
program global_init_20
    use global_init_20_m, only: tag, k
    implicit none
    interface
        subroutine global_init_20_check()
        end subroutine
    end interface
    if (.not. associated(tag)) error stop 1
    if (tag /= "abc") error stop 2
    if (.not. associated(k)) error stop 3
    if (k /= 2) error stop 4
    call global_init_20_check()
end program
