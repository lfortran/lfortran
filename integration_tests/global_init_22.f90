! A target in the file of the main program, whose components are set up at
! startup, and a pointer to one of them in a file that is compiled with
! --separate-compilation. That file calls the initializer of the module of the
! target, so the file of the main program has to define it.
module global_init_22_t
    implicit none
    type :: label_t
        character(len=4) :: text = "west"
    end type
    type(label_t), target :: labels(3)
end module global_init_22_t

program global_init_22
    use global_init_22_t, only: labels
    implicit none
    interface
        subroutine global_init_22_check()
        end subroutine
    end interface
    labels(3)%text = "east"
    call global_init_22_check()
end program global_init_22
