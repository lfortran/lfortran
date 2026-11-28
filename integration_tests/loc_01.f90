program loc_01
    implicit none
    integer(8) :: here
    integer(4) :: low
    real :: cell
    real :: cells(3)
    integer, allocatable :: arr(:)

    cell = 1.5
    cells = 2.5
    allocate(arr(3))
    arr = 0

    if (kind(loc(cell)) /= 8) error stop 1
    if (kind(loc(cells(2))) /= 8) error stop 2

    here = loc(cell)
    if (here == 0) error stop 3
    here = loc(cells)
    if (here == 0) error stop 4
    here = loc(cells(2))
    if (here == 0) error stop 5
    here = loc(arr(1))
    if (here == 0) error stop 6

    ! the address is cut to 32 bits, this only has to compile
    low = loc(arr(1))

    if (loc(cell) + 1_8 == 1_8) error stop 7
    call take(loc(cell))
    if (same(loc(cells), here)) error stop 8

    print *, "OK"
contains
    subroutine take(addr)
        integer(8), intent(in) :: addr
        if (addr == 0) error stop 9
    end subroutine

    logical function same(a, b)
        integer(8), intent(in) :: a, b
        same = a == b
    end function
end program
