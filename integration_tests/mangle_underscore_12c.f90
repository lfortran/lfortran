submodule (mangle_underscore_12_m:s1) s2
    implicit none
    integer :: base = 20
contains
    module integer function sub2(k)
        integer, intent(in) :: k
        sub2 = k + base
    end function
end submodule
