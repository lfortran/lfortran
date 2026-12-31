! Private user symbols whose names collide with the default initializer and
! guard names must not break `--separate-compilation` link-name agreement.
module global_init_15_m
    implicit none
    integer, parameter :: n = 400000
    integer, private :: __lfortran_global_init_global_init_15_m_done = 1
    integer, private :: __lfortran_global_init_global_init_15_m = 2
    integer :: a(n) = 5
contains
    integer function check_priv()
        check_priv = __lfortran_global_init_global_init_15_m_done &
            + __lfortran_global_init_global_init_15_m
    end function
end module global_init_15_m
