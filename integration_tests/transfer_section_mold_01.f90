program transfer_section_mold_01
    ! TRANSFER without SIZE: the size of the result depends on the SOURCE and on
    ! the element size of MOLD, not on the bounds or the size of a MOLD section
    implicit none
    type :: pair
        integer(4) :: a
        real(8) :: b
    end type
    integer(4) :: buf(20), two(2)
    integer(2) :: small(6)
    integer(1) :: rows(3,8)
    integer(8) :: long
    real(8) :: r(4)
    character(1), pointer :: bytes(:)
    character(5) :: word(3)
    character(3) :: text(2)
    type(pair) :: p, q
    integer :: i, lo, hi

    ! lower bound greater than 1, constant and run-time bounds
    long = 42_8 + 7_8*2_8**32
    buf = 0
    buf(11:12) = transfer(long, buf(11:12))
    if (size(transfer(long, buf(11:12))) /= 2) error stop 1
    if (any(buf(11:12) /= transfer(long, [0_4]))) error stop 2
    lo = 15
    hi = 16
    buf(lo:hi) = transfer(long, buf(lo:hi))
    if (any(buf(15:16) /= buf(11:12))) error stop 3
    if (lbound(transfer(long, buf(lo:hi)), 1) /= 1) error stop 4

    ! the section is smaller or larger than the result, has a stride or is empty
    two = [66051, 67438087]
    if (size(transfer(two, small(1:2))) /= 4) error stop 5
    if (any(transfer(transfer(two, small(1:2)), two) /= two)) error stop 6
    if (size(transfer(two, small(2:6:2))) /= 4) error stop 7
    if (size(transfer(two, small(6:1:-1))) /= 4) error stop 8
    if (size(transfer(two, small(4:3))) /= 4) error stop 9
    if (size(transfer(two(1), small(:))) /= 2) error stop 10
    if (size(transfer(two(1), small(3:))) /= 2) error stop 11
    if (size(transfer(1_1, buf(3:9))) /= 1) error stop 12

    ! a row of an array: the first subscript is not a range
    word = ['north', 'south', 'west ']
    do i = 1, 3
        rows(i,:) = 0
        rows(i,1:5) = transfer(word(i), rows(i,:))
    end do
    do i = 1, 3
        if (any(achar(rows(i,1:5)) /= [word(i)(1:1), word(i)(2:2), word(i)(3:3), &
            word(i)(4:4), word(i)(5:5)])) error stop 13
    end do
    call fill_rows(word, 3, 5)

    ! character MOLD with a lower bound of 0
    allocate(bytes(0:7))
    bytes = '-'
    bytes(4:7) = transfer(two(2), bytes(0:3))
    if (any(ichar(bytes(4:7)) /= [7, 6, 5, 4])) error stop 14
    if (any(bytes(0:3) /= '-')) error stop 15
    deallocate(bytes)
    if (size(transfer(word, text(2:2))) /= 5) error stop 16
    if (any(transfer(word(1:1)//'x', text(2:2)) /= ['nor', 'thx'])) error stop 17

    ! an object of a derived type
    p = pair(5, 2.5d0)
    if (size(transfer(p, r(3:4))) /= 2) error stop 18
    q = transfer(transfer(p, r(3:4)), q)
    if (q%a /= 5 .or. q%b /= 2.5d0) error stop 19
    print *, "ok"

contains

    subroutine fill_rows(names, n, m)
        integer, intent(in) :: n, m
        character(*), intent(in) :: names(n)
        integer(1) :: codes(n,m)
        integer :: i, j
        do i = 1, n
            codes(i,:) = transfer(names(i), codes(i,:))
        end do
        do j = 1, m
            do i = 1, n
                if (codes(i,j) /= ichar(names(i)(j:j))) error stop 20
            end do
        end do
    end subroutine

end program
