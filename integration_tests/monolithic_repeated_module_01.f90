! Two static libraries have their own compilation of the same module. The program
! has one copy of its variables.
program monolithic_repeated_module_01
    use monolithic_repeated_module_01_first, only: mrm01_open
    use monolithic_repeated_module_01_second, only: mrm01_close
    implicit none
    if (mrm01_open(3) /= 5) error stop 1
    if (mrm01_close(1) /= 4) error stop 2
    if (mrm01_open(2) /= 6) error stop 3
end program monolithic_repeated_module_01
