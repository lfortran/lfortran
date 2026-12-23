! A static library with a module, external procedures and a BLOCK DATA is linked
! twice. Their variables must exist only once.
program monolithic_repeated_lib_02
    use monolithic_repeated_lib_02_mod, only: n, mrl02_count
    implicit none
    interface
        integer function mrl02_first()
        end function mrl02_first
        integer function mrl02_second()
        end function mrl02_second
    end interface
    integer :: x, y
    common /mrl02_common/ x, y
    external :: mrl02_data
    if (x /= 1 .or. y /= 2) error stop 1
    if (mrl02_count() /= 101) error stop 2
    if (mrl02_first() /= 6) error stop 3
    if (mrl02_second() /= 7) error stop 4
    if (mrl02_count() /= 105) error stop 5
    if (n /= 15) error stop 6
    if (x /= 13 .or. y /= 2) error stop 7
end program monolithic_repeated_lib_02
