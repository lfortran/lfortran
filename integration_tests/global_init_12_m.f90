! Separately compiled module whose arrays are initialized at run time, with
! --all-mangling --mangle-underscore: the renamed initializer must still be found, and have
! the same name in every object file.
module global_init_12_m
    implicit none

    integer :: ai(257) = 5
    real(8) :: ar8(300) = 1.25d0
end module global_init_12_m
