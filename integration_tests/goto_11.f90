! Trailing labels at the end of compound statements (subroutine, if/else,
! do loop, block) must emit valid C11/C++17 (label followed by null statement).
program goto_11
    implicit none
    integer :: res

    res = 0
    call trailing_sub(res)
    if (res /= 1) error stop 1

    call trailing_if(2, res)
    if (res /= 20) error stop 2

    call trailing_if(-1, res)
    if (res /= 10) error stop 3

    call trailing_loop(res)
    if (res /= 3) error stop 4

    call trailing_block(res)
    if (res /= 5) error stop 5
contains
    subroutine trailing_sub(x)
        integer, intent(inout) :: x
        x = 1
        goto 10
        x = 99
10      continue
    end subroutine

    subroutine trailing_if(n, x)
        integer, intent(in) :: n
        integer, intent(out) :: x
        x = 0
        if (n > 0) then
            x = 20
            goto 20
            x = 99
20          continue
        else
            x = 10
            goto 30
            x = 99
30          continue
        end if
    end subroutine

    subroutine trailing_loop(x)
        integer, intent(out) :: x
        integer :: i
        x = 0
        do i = 1, 5
            if (i > 3) goto 40
            x = x + 1
40          continue
        end do
    end subroutine

    subroutine trailing_block(x)
        integer, intent(out) :: x
        x = 0
        block
            integer :: k
            k = 5
            x = k
            goto 50
            x = 99
50          continue
        end block
    end subroutine
end program
