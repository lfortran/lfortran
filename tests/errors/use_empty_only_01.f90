module use_empty_only_err_m
    implicit none
    integer, parameter :: x = 42
end module

program use_empty_only_01
    use use_empty_only_err_m, only:
    implicit none
    print *, x
end program
