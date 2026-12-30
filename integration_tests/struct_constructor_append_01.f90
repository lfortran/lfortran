! An allocatable array of derived type read by the array constructor that is
! assigned to it, with the reference to a transformational function as another item
module struct_constructor_append_01_mod
    implicit none

    type :: ticket_t
        integer :: id = 0
        character(4) :: tag = " "
        integer, allocatable :: stops(:)
    end type

    type :: queue_t
        type(ticket_t), allocatable :: waiting(:)
    end type
contains
    function printed(first, n) result(tickets)
        integer, intent(in) :: first, n
        type(ticket_t) :: tickets(n)
        integer :: i
        do i = 1, n
            tickets(i)%id = first + i - 1
            write(tickets(i)%tag, "(a, i0)") "t", first + i - 1
            tickets(i)%stops = [first + i - 1, n]
        end do
    end function

    subroutine check(tickets, ids, code)
        type(ticket_t), intent(in) :: tickets(:)
        integer, intent(in) :: ids(:), code
        character(4) :: tag
        integer :: i
        if (size(tickets) /= size(ids)) error stop code
        do i = 1, size(ids)
            write(tag, "(a, i0)") "t", ids(i)
            if (tickets(i)%id /= ids(i)) error stop code
            if (tickets(i)%tag /= tag) error stop code
            if (.not. allocated(tickets(i)%stops)) error stop code
            if (tickets(i)%stops(1) /= ids(i)) error stop code
        end do
    end subroutine
end module

program struct_constructor_append_01
    use struct_constructor_append_01_mod
    implicit none
    type(ticket_t), allocatable :: open(:), more(:)
    type(queue_t) :: desk, desks(2)
    logical :: wanted(3)
    integer :: i

    wanted = [.true., .false., .true.]
    allocate(open(2), more(3))
    open = printed(1, 2)
    more = printed(7, 3)

    open = [open, pack(more, wanted)]
    call check(open, [1, 2, 7, 9], 1)
    if (lbound(open, 1) /= 1) error stop 2
    open = [pack(open, open%id > 1), open(1)]
    call check(open, [2, 7, 9, 1], 3)
    open = [cshift(more, 1), open]
    call check(open, [8, 9, 7, 2, 7, 9, 1], 4)
    open = [open(1:2), spread(open(4), 1, 2)]
    call check(open, [8, 9, 2, 2], 5)
    open = [open, printed(4, 2)]
    call check(open, [8, 9, 2, 2, 4, 5], 6)

    ! Only the tickets that are not there yet, one more time without effect
    do i = 1, 2
        open = [open, pack(more, [.not. any(open%id == 7), .false., .false.])]
    end do
    call check(open, [8, 9, 2, 2, 4, 5, 7], 7)

    ! Allocatable components
    allocate(desk%waiting(2), desks(2)%waiting(1))
    desk%waiting = more(1:2)
    desk%waiting = [desk%waiting, pack(more, wanted)]
    call check(desk%waiting, [7, 8, 7, 9], 8)
    desks(2)%waiting = more(3:3)
    desks(2)%waiting = [desks(2)%waiting, merge(more, more, wanted)]
    call check(desks(2)%waiting, [9, 7, 8, 9], 9)
    call check(more, [7, 8, 9], 10)
    print *, "ok"
end program
