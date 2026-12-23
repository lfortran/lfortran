module monolithic_repeated_lib_01_mod
    implicit none
    integer :: ncalls = 0
    interface
        module integer function mrl01_twice(i)
            integer, intent(in) :: i
        end function mrl01_twice
    end interface
contains
    integer function mrl01_add(i, j) result(r)
        integer, intent(in) :: i, j
        ncalls = ncalls + 1
        r = i + j
    end function mrl01_add
end module monolithic_repeated_lib_01_mod
