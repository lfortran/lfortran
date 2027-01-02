! A coindexed actual argument of an INTENT(OUT) dummy is only written back
! (no prif_get), if the dummy covers all of it and nothing looks at its old
! value on entry. The others are read first.
module coarray_intent_out_01_m
    implicit none
    type :: fin
        integer :: k
    contains
        final :: finalize
    end type
contains
    subroutine finalize(x)
        type(fin), intent(inout) :: x
        x%k = 0
    end subroutine

    subroutine set_fin(v)
        type(fin), intent(out) :: v
        v%k = 7
    end subroutine
end module

program coarray_intent_out_01
    use coarray_intent_out_01_m
    implicit none
    integer :: x[*], a(4)[*], i
    real :: r[*]
    character(len=4) :: s[*]
    type :: init
        integer :: k = 7
        integer :: l
    end type
    type(init) :: t[*]
    type(fin) :: u[*]

    ! Not read
    call set(x[1])
    call set_shape(a(1:2)[1])
    call random_number(r[1])
    i = take(x[1])
    call set_len(s[1])
    call set_four(s[1])
    ! Not read, but default initialized
    call set_init(t[1])

    ! Read
    call add(x[1])
    call set_two(a(:)[1])
    call set_fin(u[1])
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

    subroutine set_len(c)
        character(len=*), intent(out) :: c
        c = "wxyz"
    end subroutine

    subroutine set_four(c)
        character(len=4), intent(out) :: c
        c = "wxyz"
    end subroutine

    subroutine set_init(v)
        type(init), intent(out) :: v
        v%l = 6
    end subroutine
end program
