! Separate compilation of a module using a named constant defined with maxval
! over a derived-type array component slice (#21066).
program modules_sepcomp_maxval_param_01
    use modules_sepcomp_maxval_param_01_m2, only: max_val
    implicit none
    if (max_val /= 7) error stop 1
    print *, "ok"
end program modules_sepcomp_maxval_param_01
