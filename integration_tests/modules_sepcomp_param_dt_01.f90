! Separate compilation of a module whose unreferenced subroutine locally uses
! a derived type and parameter from another module (#17814).
program modules_sepcomp_param_dt_01
    use modules_sepcomp_param_dt_01_m2, only: two_sub1
    implicit none
    real :: r
    call two_sub1(r)
    if (abs(r - 2.0) > 1e-6) error stop 1
    print *, "ok"
end program modules_sepcomp_param_dt_01
