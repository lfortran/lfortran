#define OFFSET 3
module source_suffix_01_c
    implicit none
contains
    integer function f_c(i)
        integer, intent(in) :: i
        f_c = i + OFFSET
    end function
end module
