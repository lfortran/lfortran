program cycle_and_exit7
! EXIT and CYCLE that name a construct called `loop` or `do_loop` act on that
! construct, not on an unnamed loop inside it.
implicit none

call exit_from_do()
call cycle_counted_do()
call cycle_and_exit_do_loop()
call exit_from_if()
call exit_from_block()

contains

    subroutine exit_from_do()
        loop: do
            do
                exit loop
            end do
            error stop "`exit loop` left only the inner loop"
        end do loop
    end subroutine

    subroutine cycle_counted_do()
        integer :: i, n
        n = 0
        LOOP: do i = 1, 3
            do while (n < 10)
                n = n + 1
                cycle loop
            end do
            error stop "`cycle loop` continued the inner loop"
        end do LOOP
        if (n /= 3) error stop
    end subroutine

    subroutine cycle_and_exit_do_loop()
        integer :: i, j, n
        n = 0
        do_loop: do i = 1, 3
            do j = 1, 3
                if (j == 2) cycle do_loop
                if (i == 3) exit do_loop
                n = n + 1
            end do
            error stop "`do_loop` was taken for the inner loop"
        end do do_loop
        if (n /= 2) error stop
    end subroutine

    subroutine exit_from_if()
        integer :: n
        n = 0
        loop: if (n == 0) then
            do
                exit loop
            end do
            error stop "`exit loop` left only the loop in the IF construct"
        end if loop
    end subroutine

    subroutine exit_from_block()
        integer :: n
        n = 0
        loop: block
            do
                do
                    exit
                end do
                n = n + 1
                exit loop
            end do
            error stop "`exit loop` left only the loop in the BLOCK construct"
        end block loop
        if (n /= 1) error stop
    end subroutine

end program
