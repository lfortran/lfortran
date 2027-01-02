! A coindexed actual argument of an INTENT(OUT) dummy is only written back
! (no prif_get), if the dummy covers all of it. The others are read first.
program coarray_intent_out_01
    implicit none
    integer :: x[*], a(4)[*], i
    real :: r[*]
    character(len=4) :: s[*]

    ! Not read
    call set(x[1])
    call set_shape(a(1:2)[1])
    call random_number(r[1])
    i = take(x[1])

    ! Read
    call add(x[1])
    call set_two(a(:)[1])
    call set_chars(s[1])
contains
    subroutine set(v)
        integer, intent(out) :: v
        v = 1
    end subroutine

    subroutine set_shape(v)
        integer, intent(out) :: v(:)
        v = 2
    end subroutine

    integer function take(v)
        integer, intent(out) :: v
        v = 3
        take = 4
    end function

    subroutine add(v)
        integer, intent(inout) :: v
        v = v + 1
    end subroutine

    subroutine set_two(v)
        integer, intent(out) :: v(2)
        v = 5
    end subroutine

    subroutine set_chars(c)
        character(len=4), intent(out) :: c
        c = "wxyz"
    end subroutine
end program
