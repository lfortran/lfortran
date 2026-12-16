module modules_101_m1
    implicit none
contains
    pure function trimmed(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len_trim(adjustl(s))) :: r
        r = trim(adjustl(s))
    end function
end module
