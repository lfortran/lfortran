program assign_goto_forward_01
! An assigned GO TO can come before every ASSIGN of its variable in the
! source, as in the BLAS routines SROTMG and DROTMG.
implicit none
integer :: n
call shared_code(n)
if (n /= 111) error stop
call no_label_list(n)
if (n /= 2) error stop
call in_select_type(1, n)
if (n /= 1) error stop
call in_select_type(1.0, n)
if (n /= 2) error stop
call in_do_concurrent(n)
if (n /= 3) error stop
call in_rank_default(reshape([1, 2], [1, 2]), n)
if (n /= 4) error stop
call equivalenced(n)
if (n /= 5) error stop
call pointer_and_allocatable(n)
if (n /= 6) error stop
contains

    subroutine shared_code(n)
    integer, intent(out) :: n
    integer :: next
    n = 0
    go to 100
50  n = n + 1
    go to next, (120, 150)
100 assign 120 to next
    go to 50
120 n = n + 10
    if (n == 11) assign 150 to next
    n = n + 99
    go to 50
150 continue
    end subroutine

    subroutine no_label_list(n)
    integer, intent(out) :: n
    integer :: next
    n = 0
    go to 20
10  n = n + 1
    go to next
20  if (n == 0) then
        assign 30 to next
    end if
    go to 10
30  n = n + 1
    end subroutine

    subroutine in_select_type(x, n)
    class(*), intent(in) :: x
    integer, intent(out) :: n
    integer :: next
    select type (x)
    type is (integer)
        assign 20 to next
    class default
        assign 30 to next
    end select
    go to next, (20, 30)
20  n = 1
    return
30  n = 2
    end subroutine

    subroutine in_do_concurrent(n)
    integer, intent(out) :: n
    integer :: next, i
    n = 0
    do concurrent (i = 1:1)
        assign 20 to next
    end do
    go to next, (20)
20  n = 3
    end subroutine

    subroutine in_rank_default(a, n)
    integer, intent(in) :: a(..)
    integer, intent(out) :: n
    integer :: next
    n = 0
    select rank (a)
    rank (1)
        error stop
    rank default
20      n = n + 1
        if (n < 4) go to 20
        assign 30 to next
        go to next, (30)
        error stop
    end select
    error stop
30  continue
    end subroutine

    subroutine equivalenced(n)
    integer, intent(out) :: n
    integer :: next, x(2)
    equivalence (next, x(1))
    n = 0
    assign 30 to next
    go to next, (20, 30)
    error stop
20  error stop
30  n = 5
    end subroutine

    subroutine pointer_and_allocatable(n)
    integer, intent(out) :: n
    integer, pointer :: p
    integer, allocatable :: a
    n = 0
    allocate(p, a)
    assign 20 to p
    go to p, (20, 30)
    error stop
20  assign 30 to a
    go to a, (30, 20)
    error stop
30  n = 6
    deallocate(p)
    end subroutine

end program
