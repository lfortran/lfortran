module associate_80_mod
    ! RETURN, CYCLE, EXIT and GO TO out of an ASSOCIATE construct keep the
    ! changes through an associate name that holds a copy of its selector
    implicit none

    type :: t
        integer :: c(2) = 0
        character(4) :: s = "abcd"
    end type

contains

    subroutine leave_by_return(x, i)
        type(t), intent(inout) :: x(:)
        integer, intent(in) :: i
        associate (w => x%c(2), s => x%s(2:3))
            w = i
            s = "XY"
            if (i == 1) return
            w = -i
        end associate
    end subroutine

    subroutine leave_two(x)
        type(t), intent(inout) :: x(:)
        integer :: i
        associate (v => x%c(1))
            v = 1
            associate (w => x%c(2))
                do i = 1, 3
                    w = i
                    v = 10*i
                    if (i == 2) return
                end do
            end associate
            v = -1
        end associate
    end subroutine

    integer function leave_by_alternate_return(x) result(r)
        type(t), intent(inout) :: x(:)
        r = 0
        associate (w => x%c(2))
            w = 8
            call alternate(*10)
            w = 9
        end associate
        return
10      r = x(1)%c(2)
    end function

    integer function total(v)
        integer, intent(in) :: v(:)
        total = sum(v)
    end function

    subroutine alternate(*)
        return 1
    end subroutine

end module

program associate_80
    use associate_80_mod
    implicit none
    type(t) :: x(3)
    integer :: i, j, n, ix(2) = [2, 1]

    call leave_by_return(x, 1)
    if (any(x%c(2) /= 1) .or. any(x%s /= "aXYd")) error stop 1
    call leave_by_return(x, 2)
    if (any(x%c(2) /= -2)) error stop 2

    call leave_two(x)
    if (any(x%c(1) /= 20) .or. any(x%c(2) /= 2)) error stop 3

    if (leave_by_alternate_return(x) /= 8) error stop 4
    if (any(x%c(2) /= 8)) error stop 5

    ! CYCLE and EXIT of the loop around the construct
    n = 0
    do i = 1, 4
        associate (w => x%c(2))
            n = n + w(3)
            w = i
            if (i < 3) cycle
            if (i == 3) exit
            w = -1
        end associate
    end do
    if (n /= 8 + 1 + 2 .or. any(x%c(2) /= 3)) error stop 6

    ! CYCLE and EXIT of a loop in the construct do not leave it, but the ones
    ! that name the loop around it do
    outer: do i = 1, 3
        associate (w => x%c(2))
            w = 0
            do j = 1, 5
                if (j == 2) cycle
                if (j == 4) exit
                w = w + j
            end do
            if (any(w /= 4)) error stop 7
            inner: do j = 1, 5
                w = 10*i + j
                if (i == 1 .and. j == 2) cycle outer
                if (i == 2 .and. j == 3) exit outer
                if (j == 4) exit inner
            end do inner
            w = -1
        end associate
    end do outer
    if (i /= 2 .or. any(x%c(2) /= 23)) error stop 8

    ! EXIT of a named construct
    check: if (n > 0) then
        associate (w => x%c(2))
            w = 5
            if (n > 0) exit check
            w = 6
        end associate
    end if check
    if (any(x%c(2) /= 5)) error stop 9

    ! GO TO in and out of the construct, also from a BLOCK and a SELECT CASE
    associate (w => x%c(2))
        w = 7
        if (n > 0) go to 20
        w = 8
20      w = w + 1
        block
            select case (n)
            case (1:)
                w = w + 1
                go to 30
            end select
        end block
        w = -1
    end associate
30  continue
    if (any(x%c(2) /= 9)) error stop 10

    associate (w => x%c(2))
        w = 11
        go to (40, 50), i
        w = 12
    end associate
40  error stop 11
50  if (any(x%c(2) /= 11)) error stop 12

    ! An associate name with a vector-subscripted selector cannot be changed,
    ! so leaving early must not change the selector either
    do i = 1, 3
        associate (w => x(i)%c(ix))
            n = w(1)
            x(i)%c = 100*i
            if (i == 1) cycle
            if (i == 2) exit
        end associate
    end do
    if (n /= 11) error stop 13
    if (any(x(1)%c /= 100) .or. any(x(2)%c /= 200)) error stop 14
    if (x(3)%c(2) /= 11) error stop 15

    ! A construct that only reads the associate name does not change the
    ! selector, nor what the selector designates after a change of a subscript
    do i = 1, 3
        x(i)%c = [i, 10*i]
    end do
    n = 0
    j = 1
    do while (j < 3)
        associate (w => x%c(j))
            n = n + w(1) + total(w)
            j = j + 1
            if (w(1) > 0) cycle
            n = -1
        end associate
    end do
    if (n /= 1 + 6 + 10 + 60) error stop 16
    j = 1
    associate (w => x%c(j))
        n = w(3)
        j = 2
        x%c(1) = 7
    end associate
    if (n /= 3 .or. any(x%c(1) /= 7)) error stop 17
    if (any(x%c(2) /= [10, 20, 30])) error stop 18
    print *, x%c(2)
end program
