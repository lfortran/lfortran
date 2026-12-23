! Two members of a static library define the same procedure: the first one is
! used, and the second one is not extracted.
program monolithic_static_lib_04
    implicit none
    interface
        integer function msl04_value()
        end function msl04_value
    end interface
    if (msl04_value() /= 1) error stop 1
end program monolithic_static_lib_04
