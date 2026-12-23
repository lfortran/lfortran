program write_implied_do_7
    implicit none

    type :: item_t
        integer :: v
    end type

    character(len=20) :: g(3) = ['A  ', 'BB ', 'CCC']
    character(len=20) :: g_empty(3) = ['A  ', '   ', 'C  ']
    character(len=4) :: s = 'abcd'
    character(len=:), allocatable :: dyn_str
    real :: x(3) = [1.0, 2.0, 3.0]
    real(8) :: d(3) = [1.5d0, 2.5d0, 3.5d0]
    type(item_t) :: items(3)
    character(len=120) :: line
    character(len=10) :: r1, r2, r3
    integer :: i, j, k1, k2, k3, u, n, m, nrec, ios

    items = [item_t(10), item_t(20), item_t(30)]
    dyn_str = 'xy'

    ! 1. Original issue #21226 pattern: formatted WRITE to file with trim() and real
    n = 3
    open(newunit=u, status='scratch', action='readwrite')
    write(u, '(*(a, f4.1, 1x))') (trim(g(i)), x(i), i=1, n)
    rewind(u)
    nrec = 0
    do
        read(u, '(a)', iostat=ios) line
        if (ios /= 0) exit
        nrec = nrec + 1
        if (nrec == 1) then
            if (trim(line) /= 'A 1.0 BB 2.0 CCC 3.0') error stop 1
        end if
    end do
    close(u)
    if (nrec /= 1) error stop 2

    ! 2. Empty trimmed string in the middle of the implied-do
    open(newunit=u, status='scratch', action='readwrite')
    write(u, '(*(a, i0, 1x))') (trim(g_empty(i)), i, i=1, n)
    rewind(u)
    read(u, '(a)') line
    if (trim(line) /= 'A1 2 C3') error stop 3
    read(u, '(a)', iostat=ios) line
    if (ios >= 0) error stop 4
    close(u)

    ! 3. Integer before allocatable string and after (exercises struct alignment padding)
    write(line, '(*(i0, ":", a, "=", f3.1, 1x))') (i, trim(g(i)), x(i), i=1, n)
    if (trim(line) /= '1:A=1.0 2:BB=2.0 3:CCC=3.0') error stop 5

    write(line, '(*(a, ":", f3.1, 1x))') (trim(g(i)), d(i), i=1, n)
    if (trim(line) /= 'A:1.5 BB:2.5 CCC:3.5') error stop 6

    ! 4. Internal-file formatted write with trim() and integer
    write(line, '(*(a, i1))') (trim(g(i)), i, i=1, n)
    if (trim(line) /= 'A1BB2CCC3') error stop 7

    ! 5. List-directed write to file
    open(newunit=u, status='scratch', action='readwrite')
    write(u, *) (trim(g(i)), i, i=1, n)
    rewind(u)
    read(u, '(a)') line
    read(line, *, iostat=ios) r1, k1, r2, k2, r3, k3
    if (ios /= 0) error stop 8
    if (trim(r1) /= 'A' .or. trim(r2) /= 'BB' .or. trim(r3) /= 'CCC') error stop 9
    if (k1 /= 1 .or. k2 /= 2 .or. k3 /= 3) error stop 10
    read(u, '(a)', iostat=ios) line
    if (ios >= 0) error stop 11
    close(u)

    ! 6. Loop-dependent substring length, concatenation with trim, and allocatable scalar
    write(line, '(*(a, i1))') (s(1:i), i, i=1, n)
    if (trim(line) /= 'a1ab2abc3') error stop 12

    write(line, '(*(a, i1))') (trim(g(i)) // ':', i, i=1, n)
    if (trim(line) /= 'A:1BB:2CCC:3') error stop 13

    write(line, '(*(a, i1))') (dyn_str, i, i=1, n)
    if (trim(line) /= 'xy1xy2xy3') error stop 14

    ! 7. Assumed-length dummy character argument
    call check_assumed('pq  ', n)

    ! 8. Sibling items before and after the implied-do
    write(line, '(a, 3(a, i1), a)') '[', (trim(g(i)), i, i=1, n), ']'
    if (trim(line) /= '[A1BB2CCC3]') error stop 15

    ! 9. Nested implied-do with runtime bounds and constant inner bound
    m = 2
    write(line, '(*(a, i1))') ((trim(g(i)), j, j=1, m), i=1, n)
    if (trim(line) /= 'A1A2BB1BB2CCC1CCC2') error stop 16

    write(line, '(*(a, 2i1, 1x))') (trim(g(i)), (i + j, j=1, 2), i=1, n)
    if (trim(line) /= 'A23 BB34 CCC45') error stop 17

    ! 10. Mixed trim() and derived type with runtime bound
    write(line, '(*(a, "=", i0, 1x))') (trim(g(i)), items(i), i=1, n)
    if (trim(line) /= 'A=10 BB=20 CCC=30') error stop 18

    ! 11. Zero-trip implied-do writes one empty record
    n = 0
    open(newunit=u, status='scratch', action='readwrite')
    write(u, '(*(a, f4.1, 1x))') (trim(g(i)), x(i), i=1, n)
    rewind(u)
    nrec = 0
    do
        read(u, '(a)', iostat=ios) line
        if (ios /= 0) exit
        nrec = nrec + 1
        if (trim(line) /= '') error stop 19
    end do
    close(u)
    if (nrec /= 1) error stop 20

contains

    subroutine check_assumed(prefix, count)
        character(*), intent(in) :: prefix
        integer, intent(in) :: count
        character(len=80) :: buf
        integer :: idx

        write(buf, '(*(a, i1))') (trim(prefix), idx, idx=1, count)
        if (trim(buf) /= 'pq1pq2pq3') error stop 21

        write(buf, '(*(a, i1))') (prefix, idx, idx=1, count)
        if (trim(buf) /= 'pq  1pq  2pq  3') error stop 22
    end subroutine

end program write_implied_do_7
