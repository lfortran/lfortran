module modules_96_m2
    ! Uses one procedure of modules_96_m1, whose object file already holds
    ! the code of the intrinsics that module calls.
    use modules_96_m1, only: greet
    implicit none
contains
    integer function twice(n)
        integer, intent(in) :: n
        twice = 2*n
    end function

    function welcome(s) result(r)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: r
        r = greet(s)
    end function
end module
