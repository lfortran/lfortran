program string_126
    implicit none
    character(len=1) :: a = "a"
    character(len=2) :: b
    character(len=5) :: s1 = "hello", s2 = "world"
    character(len=12) :: c
    character(len=3) :: d
    character(len=2) :: loop_res
    integer :: i

    ! Direct concatenation in print (allocatable string result)
    print *, "x" // a

    ! Assignment of concatenation to variable and formatted print
    b = "x" // a
    print "(a)", b
    if (b /= "xa") error stop
    if (len("x" // a) /= 2) error stop

    ! Chained concatenation
    c = s1 // ", " // s2
    print "(a)", c
    if (c /= "hello, world") error stop
    if (len(s1 // ", " // s2) /= 12) error stop

    ! Concatenation with empty strings
    if (("" // a) /= "a") error stop
    if ((a // "") /= "a") error stop

    ! Concatenation of two variables
    d = a // b
    if (d /= "axa") error stop

    ! Repeated concatenation in a loop
    do i = 1, 5
        loop_res = "x" // a
        if (loop_res /= "xa") error stop
    end do
end program string_126
