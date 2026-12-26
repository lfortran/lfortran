module source_suffix_01_b
    implicit none
contains
    integer function f_b(i)
        integer, intent(in) :: i
        f_b = i + 2
    end function
end module
