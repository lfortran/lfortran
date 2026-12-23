! The static library with the modules and the submodule is linked twice.
program monolithic_repeated_lib_01
    use monolithic_repeated_lib_01_mod, only: mrl01_add, ncalls
    use monolithic_repeated_lib_01_user, only: mrl01_four_times
    implicit none
    if (mrl01_add(1, 2) /= 3) error stop 1
    if (mrl01_four_times(5) /= 20) error stop 2
    if (ncalls /= 3) error stop 3
end program monolithic_repeated_lib_01
