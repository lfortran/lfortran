module separate_compilation_78a
    implicit none
contains
    function trimmed(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len_trim(adjustl(s))) :: r
        r = trim(adjustl(s))
    end function
end module
