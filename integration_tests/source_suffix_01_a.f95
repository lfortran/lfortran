module source_suffix_01_a
    implicit none
contains
    integer function f_a(i)
        integer, intent(in) :: i
        f_a = i + 1
    end function
end module
