module monolithic_repeated_lib_02_mod
    implicit none
    integer :: n = 10
contains
    integer function mrl02_count() result(r)
        integer, save :: k = 100
        k = k + 1
        n = n + 1
        r = k
    end function mrl02_count
end module monolithic_repeated_lib_02_mod
