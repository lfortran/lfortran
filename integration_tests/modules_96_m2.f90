module modules_96_m2
    ! Uses one procedure of modules_96_m1, whose object file already holds
    ! the code of the intrinsics that module calls.
    use modules_96_m1, only: count_nonblank
    implicit none
contains
    integer function twice(n)
        integer, intent(in) :: n
        twice = 2*n
    end function

    integer function twice_nonblank(s)
        character(len=*), intent(in) :: s
        twice_nonblank = 2*count_nonblank(s)
    end function
end module
