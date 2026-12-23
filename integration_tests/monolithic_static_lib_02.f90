! A procedure in an object file replaces the default one in a static library.
program monolithic_static_lib_02
    implicit none
    interface
        integer function msl02_driver()
        end function msl02_driver
    end interface
    if (msl02_driver() /= 12) error stop 1
end program monolithic_static_lib_02
