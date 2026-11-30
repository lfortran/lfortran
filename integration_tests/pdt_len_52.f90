! A recursive allocatable component of a type with a length parameter: each
! node's next node has its own deferred length, so the nodes of one list can
! have different lengths (7.5.4.1 C749, 7.2). A component starts unallocated.
! The list is walked with a pointer with a deferred length, which takes the
! length of each target it is associated with (10.2.2.3).
module pdt_len_52_m
    implicit none
    type :: node(n)
        integer, len :: n
        integer :: vals(n)
        type(node(:)), allocatable :: next
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    recursive subroutine push(list, m)
        type(node(:)), allocatable, intent(inout) :: list
        integer, intent(in) :: m
        integer :: i
        if (.not. allocated(list)) then
            allocate(node(m) :: list)
            list%vals = [(i, i = 1, m)]
        else
            call push(list%next, m)
        end if
    end subroutine
end module

program pdt_len_52
    use pdt_len_52_m
    implicit none
    type(node(:)), allocatable, target :: head
    type(node(:)), pointer :: p
    type(node(4)) :: single
    integer :: count, total, k

    if (allocated(single%next)) error stop "single%next allocated"

    do k = 1, 4
        call push(head, rt(k))
    end do

    count = 0
    total = 0
    p => head
    do
        count = count + 1
        if (p%n /= count) error stop "node length"
        if (size(p%vals) /= count) error stop "node size"
        total = total + sum(p%vals)
        if (.not. allocated(p%next)) exit
        p => p%next
    end do
    if (count /= 4) error stop "list length"
    if (total /= 1 + 3 + 6 + 10) error stop "total"
    if (p%n /= 4 .or. p%vals(4) /= 4) error stop "last node"

    ! A copy of the head copies the whole chain
    single%vals = 0
    allocate(single%next, source=head)
    if (single%next%next%n /= 2) error stop "copied chain"
    single%next%next%vals = -1
    if (any(head%next%vals /= [1, 2])) error stop "copy aliases the original"
    deallocate(head)
    print *, "ok"
end program
