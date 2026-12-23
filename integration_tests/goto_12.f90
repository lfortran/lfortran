program goto_12
    implicit none

    call test_select_case()
    call test_select_type()
    call test_select_rank()
    call test_if_construct()

contains

    subroutine test_select_case()
        integer :: x, res, i, total

        ! Basic goto to labeled end select from case
        res = 0
        x = 1
        select case (x)
        case (1)
            res = 10
            goto 20
            res = 99
        case default
            res = 20
20      end select
        if (res /= 10) error stop 1

        ! Goto to labeled endselect (no space) from case default
        res = 0
        x = 5
        select case (x)
        case (1)
            res = 10
        case default
            res = 25
            goto 21
            res = 99
21      endselect
        if (res /= 25) error stop 2

        ! Construct name + labeled end select + label on select case itself
        res = 0
        x = 2
10      my_sel: select case (x)
        case (1)
            res = 1
        case (2)
            res = 22
            goto 22
            res = 99
        case default
            res = 3
22      end select my_sel
        if (res /= 22) error stop 3

        ! Empty select case with labeled end select
        res = 1
        select case (x)
23      end select
        if (res /= 1) error stop 4

        ! Labeled end select inside a do loop
        total = 0
        do i = 1, 4
            select case (i)
            case (1, 3)
                total = total + i
                goto 24
                total = total + 100
            case default
                total = total + 10
24          end select
        end do
        if (total /= 1 + 10 + 3 + 10) error stop 5
    end subroutine

    subroutine test_select_type()
        type :: t_base
            integer :: v = 0
        end type
        type, extends(t_base) :: t_child
            integer :: w = 0
        end type
        class(t_base), allocatable :: obj
        integer :: res

        allocate(t_child :: obj)
        res = 0
        select type (obj)
        type is (t_child)
            res = 42
            goto 30
            res = 99
        class default
            res = -1
30      end select
        if (res /= 42) error stop 6

        res = 0
        st_name: select type (p => obj)
        class is (t_base)
            res = 43
            goto 31
            res = 99
31      end select st_name
        if (res /= 43) error stop 7
    end subroutine

    subroutine test_select_rank()
        integer :: a(3)
        integer :: res
        a = [1, 2, 3]
        res = rank_helper(a)
        if (res /= 11) error stop 8
    end subroutine

    integer function rank_helper(x) result(res)
        integer, intent(in) :: x(..)
        res = 0
        sr_name: select rank (x)
        rank (1)
            res = 11
            goto 40
            res = 99
        rank default
            res = -1
40      end select sr_name
    end function

    subroutine test_if_construct()
        integer :: x, res, i, total

        ! Simple if with labeled end if
        res = 0
        x = 1
        if (x == 1) then
            res = 10
            goto 50
            res = 99
50      end if
        if (res /= 10) error stop 9

        ! if / else with labeled endif (no space)
        res = 0
        x = 2
        if (x == 1) then
            res = 10
            goto 51
            res = 99
        else
            res = 20
            goto 51
            res = 88
51      endif
        if (res /= 20) error stop 10

        ! if / else if / elseif / else with labeled end if; goto from each branch
        do i = 1, 4
            res = 0
            if (i == 1) then
                res = 1
                goto 60
                res = 99
            else if (i == 2) then
                res = 2
                goto 60
                res = 99
            elseif (i == 3) then
                res = 3
                goto 60
                res = 99
            else
                res = 4
                goto 60
                res = 99
60          end if
            if (res /= i) error stop 11
        end do

        ! Named if construct + label on if + labeled end if
        res = 0
        x = 2
70      my_if: if (x == 1) then
            res = 1
        else if (x == 2) then my_if
            res = 72
            goto 71
            res = 99
        else my_if
            res = 3
71      end if my_if
        if (res /= 72) error stop 12

        ! Constant true condition with goto to labeled end if
        res = 0
        if (.true.) then
            res = 80
            goto 80
            res = 99
        else
            res = -1
80      end if
        if (res /= 80) error stop 13

        ! Labeled end if inside a do loop
        total = 0
        do i = 1, 3
            if (i == 2) then
                total = total + 20
                goto 90
                total = total + 100
            else
                total = total + i
90          end if
        end do
        if (total /= 1 + 20 + 3) error stop 14
    end subroutine

end program
