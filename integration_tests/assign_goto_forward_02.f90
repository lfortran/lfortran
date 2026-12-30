program assign_goto_forward_02
! The variable of ASSIGN and assigned GO TO statements can be typed
! implicitly inside a construct and used after it, and the other way around.
! GFortran makes it local to the arm of the construct.
integer :: m(2, 2)
m = 1
call assign_in_select_type(1, n)
if (n /= 1) error stop
call assign_in_select_type(1.0, n)
if (n /= 2) error stop
call assign_in_select_rank([1, 2], n)
if (n /= 1) error stop
call assign_in_select_rank(m, n)
if (n /= 2) error stop
call goto_in_select_type(1, n)
if (n /= 1) error stop
contains

    subroutine assign_in_select_type(x, n)
    class(*), intent(in) :: x
    integer, intent(out) :: n
    select type (x)
    type is (integer)
        assign 20 to next
    class default
        assign 30 to next
    end select
    n = 0
    go to next, (20, 30)
    error stop
20  n = 1
    return
30  n = 2
    end subroutine

    subroutine assign_in_select_rank(a, n)
    integer, intent(in) :: a(..)
    integer, intent(out) :: n
    select rank (a)
    rank (1)
        assign 20 to next
    rank default
        assign 30 to next
    end select
    n = 0
    go to next, (20, 30)
    error stop
20  n = 1
    return
30  n = 2
    end subroutine

    subroutine goto_in_select_type(x, n)
    class(*), intent(in) :: x
    integer, intent(out) :: n
    n = 0
    go to 100
5   select type (x)
    type is (integer)
        go to next, (20, 30)
    end select
    error stop
100 assign 20 to next
    go to 5
20  n = 1
    return
30  n = 2
    end subroutine

end program
