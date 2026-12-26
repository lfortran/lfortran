! Separately compiled module whose arrays are initialized at run time, with
! --apply-fortran-mangling: the renamed initializer must still be found, and have
! the same name in every object file.
module global_init_10_m
    implicit none

    integer :: ai(257) = 1
    real(8) :: ar8(300) = 2.5d0
end module global_init_10_m
