module modules_99_m1
    ! The declarations of the dummy arguments and results of these
    ! procedures call intrinsics.
    implicit none
contains
    function trimmed(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len_trim(adjustl(s))) :: r
        r = trim(adjustl(s))
    end function

    function ones(s) result(r)
        character(len=*), intent(in) :: s
        integer :: r(len_trim(adjustl(s)))
        r = 1
    end function

    subroutine fill(s, t)
        character(len=*), intent(in) :: s
        character(len=len_trim(s)), intent(out) :: t
        t = repeat("x", len(t))
    end subroutine
end module
