subroutine msl01_dead()
    implicit none
    interface
        subroutine msl01_never_defined()
        end subroutine msl01_never_defined
    end interface
    call msl01_never_defined()
end subroutine msl01_dead
