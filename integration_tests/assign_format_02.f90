! Assigned formats in procedures with ENTRY points. The next program unit uses
! the same variable and the same labels for other FORMAT statements. A variable
! can have the name of the main program.
subroutine assign_format_02_sub(s, k)
    implicit none
    character(*), intent(out) :: s
    integer, intent(in) :: k
    integer :: n
    assign 9 to n
    write (s, n) k
    return
    entry assign_format_02_sub_a(s, k)
    assign 8 to n
    write (s, n) k
9   format ('sub', i3)
8   format ('entry', i3)
end subroutine

subroutine assign_format_02_next(s, k)
    implicit none
    character(*), intent(out) :: s
    integer, intent(in) :: k
    integer :: n
    assign 9 to n
    write (s, n) k
9   format ('next', i3)
end subroutine

subroutine assign_format_02_prog(s, k)
    ! An implicitly typed local variable with the name of the main program
    implicit integer (a)
    character(*), intent(out) :: s
    integer, intent(inout) :: k
    assign 9 to assign_format_02
    write (s, assign_format_02) k
    k = 0
    read (s, fmt=assign_format_02) k
    print assign_format_02, k
9   format (i5)
end subroutine

integer function assign_format_02_fun(s)
    implicit none
    character(*), intent(in) :: s
    integer :: assign_format_02_fun_a, n, k
8   format (i2)
    assign 8 to n
    read (s, n) k
    assign_format_02_fun = k
    return
    entry assign_format_02_fun_a(s)
    assign 9 to n
    read (s, n) k
    assign_format_02_fun_a = k
9   format (2x, i3)
end function

program assign_format_02
    implicit none
    integer, external :: assign_format_02_fun, assign_format_02_fun_a
    character(10) :: s
    integer :: n

    call assign_format_02_sub(s, 1)
    if (s /= "sub  1") error stop 1
    call assign_format_02_sub_a(s, 2)
    if (s /= "entry  2") error stop 2
    call assign_format_02_next(s, 3)
    if (s /= "next  3") error stop 3
    if (assign_format_02_fun("12345") /= 12) error stop 4
    if (assign_format_02_fun_a("12345") /= 345) error stop 5
    assign 9 to n
    write (s, n) 4
    if (s /= "main  4") error stop 6
    n = 5
    call assign_format_02_prog(s, n)
    if (s /= "    5" .or. n /= 5) error stop 7
9   format ('main', i3)
end program
