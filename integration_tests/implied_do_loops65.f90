module implied_do_loops65_mod
    implicit none
    type :: item
        integer :: code
    end type item
    type :: shelf
        type(item) :: slots(3)
    end type shelf
    type :: room
        type(shelf) :: s
    end type room
    type :: row
        integer, allocatable :: cells(:)
    end type row
    type :: sheet
        type(row), allocatable :: rows(:)
    end type sheet
contains
    integer function total(s) result(t)
        type(shelf), intent(in) :: s(:)
        integer :: i, j
        t = 0
        do i = 1, size(s)
            do j = 1, 3
                t = t + s(i)%slots(j)%code
            end do
        end do
    end function total
end module implied_do_loops65_mod

program implied_do_loops65
    ! Implied-do of structure constructors in a structure constructor in an array constructor
    use implied_do_loops65_mod
    implicit none
    type(shelf) :: store(1), pair(2)
    type(room) :: rooms(2)
    type(sheet), allocatable :: book(:)
    integer :: n, k, m

    store = [shelf([(item(10*n), n=1,3)])]
    if (store(1)%slots(1)%code /= 10) error stop 1
    if (store(1)%slots(3)%code /= 30) error stop 2

    pair = [(shelf([(item(10*n + k), n=1,3)]), k=1,2)]
    if (pair(1)%slots(1)%code /= 11) error stop 3
    if (pair(2)%slots(3)%code /= 32) error stop 4

    rooms = [room(shelf([(item(n), n=1,3)])), room(shelf([(item(-n), n=1,3)]))]
    if (rooms(1)%s%slots(3)%code /= 3) error stop 5
    if (rooms(2)%s%slots(2)%code /= -2) error stop 6

    if (total([shelf([(item(n), n=1,3)]), shelf([(item(100*n), n=1,3)])]) /= 606) &
        error stop 7

    book = [sheet([(row([k]), k=1,2)]), sheet([(row([k]), k=1,3)])]
    if (size(book) /= 2) error stop 8
    if (size(book(1)%rows) /= 2) error stop 9
    if (size(book(2)%rows) /= 3) error stop 10
    if (book(1)%rows(2)%cells(1) /= 2) error stop 11
    if (book(2)%rows(3)%cells(1) /= 3) error stop 12

    book = [(sheet([(row([(10*n + m, m=1,n)]), k=1,n+1)]), n=1,2)]
    if (size(book) /= 2) error stop 13
    if (size(book(1)%rows) /= 2) error stop 14
    if (size(book(2)%rows) /= 3) error stop 15
    if (any(book(2)%rows(3)%cells /= [21, 22])) error stop 16
    if (any(book(1)%rows(1)%cells /= [11])) error stop 17
    print *, "OK"
end program implied_do_loops65
