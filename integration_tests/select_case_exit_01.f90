program select_case_exit_01
    implicit none

    call test_integer_direct_exit()
    call test_integer_if_exit()
    call test_default_only_exit()
    call test_character_exit()
    call test_do_inside_select_case()
    call test_select_case_inside_do()
    call test_nested_select_case()
    call test_case_insensitive_name()
    call test_sequential_named_select_in_loop()
    print *, "ok"

contains

    subroutine test_integer_direct_exit()
        integer :: res, k

        ! Constant selector with direct exit
        res = 0
        outer1: select case (2)
            case (1)
                res = 10
            case (2)
                res = 20
                exit outer1
                res = 99
            case default
                res = 30
        end select outer1
        if (res /= 20) error stop 1

        ! Variable selector with range and direct exit
        k = 3
        res = 0
        outer2: select case (k)
            case (1)
                res = 10
            case (2:4)
                res = 25
                exit outer2
                res = 99
            case default
                res = 30
        end select outer2
        if (res /= 25) error stop 2

        ! Direct exit from case default
        k = 100
        res = 0
        outer3: select case (k)
            case (1)
                res = 10
            case default
                res = 40
                exit outer3
                res = 99
        end select outer3
        if (res /= 40) error stop 3
    end subroutine

    subroutine test_integer_if_exit()
        integer :: res, k
        k = 2
        res = 0
        outer: select case (k)
            case (1)
                res = 10
            case (2)
                res = 20
                if (res == 20) exit outer
                res = 99
            case default
                res = 30
        end select outer
        if (res /= 20) error stop 4
    end subroutine

    subroutine test_default_only_exit()
        integer :: res, k
        k = 5
        res = 0
        only_def: select case (k)
            case default
                res = 30
                exit only_def
                res = 99
        end select only_def
        if (res /= 30) error stop 5

        res = 0
        only_def_if: select case (k)
            case default
                res = 35
                if (k == 5) exit only_def_if
                res = 99
        end select only_def_if
        if (res /= 35) error stop 6
    end subroutine

    subroutine test_character_exit()
        character(len=8) :: s
        integer :: res

        s = "beta    "
        res = 0
        char_sel: select case (trim(s))
            case ("alpha")
                res = 1
            case ("beta")
                res = 2
                exit char_sel
                res = 99
            case default
                res = 3
        end select char_sel
        if (res /= 2) error stop 7

        s = "gamma"
        res = 0
        char_sel2: select case (s)
            case ("alpha")
                res = 1
            case default
                res = 4
                if (len_trim(s) == 5) exit char_sel2
                res = 99
        end select char_sel2
        if (res /= 4) error stop 8
    end subroutine

    subroutine test_do_inside_select_case()
        integer :: i, res, k

        ! Named exit leaves both the DO loop and the SELECT CASE
        k = 2
        res = 0
        outer: select case (k)
            case (1)
                res = -1
            case (2)
                do i = 1, 5
                    res = res + i
                    if (i == 3) exit outer
                end do
                res = 999
            case default
                res = -2
        end select outer
        if (res /= 6) error stop 9

        ! Unnamed exit leaves only the DO loop, not the SELECT CASE
        res = 0
        outer2: select case (k)
            case (2)
                do i = 1, 5
                    res = res + i
                    if (i == 3) exit
                end do
                res = res + 100
            case default
                res = -1
        end select outer2
        if (res /= 106) error stop 10
    end subroutine

    subroutine test_select_case_inside_do()
        integer :: i, res

        ! exit inner only leaves SELECT CASE; loop continues
        res = 0
        loop1: do i = 1, 4
            inner: select case (i)
                case (1)
                    res = res + 1
                    exit inner
                    res = res + 1000
                case (2, 3)
                    res = res + 10
                    if (i == 2) exit inner
                    res = res + 2
                case default
                    res = res + 100
            end select inner
            res = res + 1
        end do loop1
        ! i=1: 1+1=2; i=2: 10+1=11; i=3: 10+2+1=13; i=4: 100+1=101 => total 127
        if (res /= 127) error stop 11

        ! exit loop2 leaves the DO loop from inside SELECT CASE
        res = 0
        loop2: do i = 1, 5
            inner2: select case (i)
                case (1, 2)
                    res = res + i
                case (3)
                    res = res + 10
                    exit loop2
                case default
                    res = res + 100
            end select inner2
        end do loop2
        if (res /= 13) error stop 12

        ! Unnamed exit inside named SELECT CASE exits enclosing DO loop
        res = 0
        do i = 1, 5
            inner3: select case (i)
                case (1, 2)
                    res = res + i
                case (3)
                    res = res + 20
                    exit
                case default
                    res = res + 100
            end select inner3
        end do
        if (res /= 23) error stop 13
    end subroutine

    subroutine test_nested_select_case()
        integer :: a, b, res

        a = 1
        b = 2
        res = 0
        outer: select case (a)
            case (1)
                inner: select case (b)
                    case (1)
                        res = 1
                    case (2)
                        res = 2
                        exit inner
                        res = 99
                end select inner
                res = res + 10
            case default
                res = -1
        end select outer
        if (res /= 12) error stop 14

        res = 0
        outer2: select case (a)
            case (1)
                inner2: select case (b)
                    case (2)
                        res = 5
                        exit outer2
                        res = 99
                end select inner2
                res = res + 100
            case default
                res = -1
        end select outer2
        if (res /= 5) error stop 15
    end subroutine

    subroutine test_case_insensitive_name()
        integer :: res, k
        k = 1
        res = 0
        MyCase: select case (k)
            case (1)
                res = 42
                exit mycase
                res = 99
            case default
                res = 0
        end select MYCASE
        if (res /= 42) error stop 16
    end subroutine

    subroutine test_sequential_named_select_in_loop()
        integer :: i, j, res
        res = 0
        outer_loop: do i = 1, 3
            inner_loop: do j = 1, 3
                sel1: select case (j)
                    case (1)
                        res = res + 1
                        exit sel1
                    case (2)
                        res = res + 10
                        exit sel1
                    case default
                        res = res + 100
                end select sel1
            end do inner_loop
            if (i == 2) exit outer_loop
        end do outer_loop
        if (res /= 222) error stop 17
    end subroutine

end program select_case_exit_01
