! The C object file and the static library define the same procedure: the object
! file is used, also by the other procedures of the library.
program monolithic_static_lib_05
    implicit none
    interface
        integer function msl05_value()
        end function msl05_value
        integer function msl05_twice()
        end function msl05_twice
    end interface
    if (msl05_value() /= 1) error stop 1
    if (msl05_twice() /= 2) error stop 2
end program monolithic_static_lib_05
