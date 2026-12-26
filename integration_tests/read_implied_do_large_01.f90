program read_implied_do_large_01
! READ with an implied DO loop that has constant bounds and many values.
! Each statement must compile quickly and read the items in list order.
implicit none
integer, parameter :: dp = kind(1.0d0)
integer, parameter :: nx = 400, ny = 300, nz = 3, nlong = 6000
type :: sample
    integer :: tag
    real(dp) :: weight
end type
integer :: lu, i, j, k, ios, first, last
real(dp) :: got(nx, ny), want(nx, ny)
integer :: cube(nz, 40, 30), ids(nlong)
real :: short(nlong), head(4)
complex :: cz(1200)
character(len=3) :: words(1100), marker
logical :: flags(1100)
type(sample) :: list(1250)
type :: row
    integer, pointer :: col(:)
end type
type(row) :: rows(350)
type :: slot
    integer, pointer :: number
end type
type(slot) :: slots(1010)
integer :: pair(2)
character(len=4) :: tail(1050)

do j = 1, ny
    do i = 1, nx
        want(i, j) = i + j/128.0_dp
    end do
end do

! Formatted, with a nested loop, and a record count that is not whole.
open(newunit=lu, status='scratch', form='formatted')
write(lu, '(7f14.7)') want
write(lu, '(a)') 'end'
rewind(lu)
got = 0
read(lu, '(7f14.7)') ((got(i, j), i=1, nx), j=1, ny)
if (any(got /= want)) error stop 1
if (i /= nx + 1 .or. j /= ny + 1) error stop 2
read(lu, '(a)') marker
if (marker /= 'end') error stop 3
close(lu)

! Formatted, with items before and after the loops.
open(newunit=lu, status='scratch', form='formatted')
write(lu, '(i5, 4f8.2)') 17, 0.25, 0.5, 0.75, 1.25
write(lu, '(10i7)') (((i*10000 + j*100 + k, i=1, nz), k=1, 30), j=1, 40), -5
rewind(lu)
read(lu, '(i5, 4f8.2, /, (10i7))') first, head, &
    (((cube(i, j, k), i=1, nz), k=1, 30), j=1, 40), last
if (first /= 17 .or. last /= -5) error stop 4
if (any(head /= [0.25, 0.5, 0.75, 1.25])) error stop 5
do k = 1, 30
    do j = 1, 40
        do i = 1, nz
            if (cube(i, j, k) /= i*10000 + j*100 + k) error stop 6
        end do
    end do
end do
close(lu)

! List-directed, backwards, with two items for each iteration.
open(newunit=lu, status='scratch', form='formatted')
do i = nlong, 1, -1
    write(lu, *) 2*i, i + 0.5
end do
rewind(lu)
read(lu, *) (ids(i), short(i), i=nlong, 1, -1)
if (i /= 0) error stop 7
do i = 1, nlong
    if (ids(i) /= 2*i .or. short(i) /= i + 0.5) error stop 8
end do
! The end of the file is an end-of-file condition here as well.
rewind(lu)
read(lu, *, iostat=ios) (short(i), i=1, nlong), (short(i), i=1, nlong), head(1)
if (ios >= 0) error stop 9
close(lu)

! Unformatted, against the array element order, and into a component.
open(newunit=lu, status='scratch', form='unformatted')
write(lu) transpose(want)
write(lu) want(:, 1:4)
rewind(lu)
got = 0
read(lu) ((got(i, j), j=1, ny), i=1, nx)
if (any(got /= want)) error stop 10
read(lu) (list(i)%weight, i=1, 1250)
if (any(list%weight /= reshape(want(:, 1:4), [1250]))) error stop 11
close(lu)

! Other types.
open(newunit=lu, status='scratch', form='formatted')
write(lu, '(5(2f9.1))') (cmplx(i, -i), i=1, 1200)
write(lu, '(20a3)') (achar(97 + mod(i, 26))//'x'//achar(48 + mod(i, 10)), i=1, 1100)
write(lu, '(40l2)') (mod(i, 3) == 0, i=1, 1100)
rewind(lu)
read(lu, '(5(2f9.1))') (cz(i), i=1, 1200)
read(lu, '(20a3)') (words(i), i=1, 1100)
read(lu, '(40l2)') (flags(i), i=1, 1100)
close(lu)
do i = 1, 1200
    if (cz(i) /= cmplx(i, -i)) error stop 12
end do
do i = 1, 1100
    if (words(i) /= achar(97 + mod(i, 26))//'x'//achar(48 + mod(i, 10))) error stop 13
    if (flags(i) .neqv. mod(i, 3) == 0) error stop 14
end do

! Two loops with the same variable, which keeps the value from the last one.
open(newunit=lu, status='scratch', form='unformatted')
write(lu) [(3*i, i=1, 2102)]
rewind(lu)
read(lu) (pair(i), i=1, 2), (ids(i), i=1, 2100)
if (i /= 2101 .or. any(pair /= [3, 6])) error stop 15
if (ids(1) /= 9 .or. ids(2100) /= 6306) error stop 16
close(lu)

! Formatted, into pointer components.
open(newunit=lu, status='scratch', form='formatted')
write(lu, '(12i6)') (5*i, i=1, 1400)
rewind(lu)
do i = 1, 350
    allocate(rows(i)%col(4))
end do
read(lu, '(12i6)') ((rows(i)%col(j), j=1, 4), i=1, 350)
if (i /= 351 .or. j /= 5) error stop 17
do i = 1, 350
    do j = 1, 4
        if (rows(i)%col(j) /= 5*(4*(i - 1) + j)) error stop 18
    end do
    deallocate(rows(i)%col)
end do
close(lu)

! Substrings whose bounds use the loop variable.
open(newunit=lu, status='scratch', form='formatted')
write(lu, '(30a3)') ('p'//achar(97 + mod(i, 26))//'q', i=1, 1050)
rewind(lu)
tail = '----'
read(lu, '(30(a2, 1x))') (tail(i)(3 - mod(i, 2):), i=1, 1050)
do i = 1, 1050
    if (mod(i, 2) == 0) then
        if (tail(i) /= '--p'//achar(97 + mod(i, 26))) error stop 19
    else if (tail(i) /= '-p'//achar(97 + mod(i, 26))//' ') then
        error stop 20
    end if
end do
close(lu)

! ... and without a format.
open(newunit=lu, status='scratch', form='formatted')
write(lu, '(a2)') (achar(97 + mod(i, 26))//'z', i=1, 1050)
rewind(lu)
tail = '----'
read(lu, *) (tail(i)(2:3), i=1, 1050)
do i = 1, 1050
    if (tail(i) /= '-'//achar(97 + mod(i, 26))//'z-') error stop 21
end do
close(lu)

! Scalar pointer components, which are not read in a loop.
open(newunit=lu, status='scratch', form='formatted')
do i = 1, 1010
    allocate(slots(i)%number)
    write(lu, *) 7*i
end do
rewind(lu)
read(lu, *) (slots(i)%number, i=1, 1010)
if (i /= 1011) error stop 22
do i = 1, 1010
    if (slots(i)%number /= 7*i) error stop 23
    deallocate(slots(i)%number)
end do
close(lu)

! Many loops that are short each.
open(newunit=lu, status='scratch', form='formatted')
write(lu, '(10i7)') (i, i=1, 2400)
rewind(lu)
read(lu, *) (ids(i), i=1, 400), (ids(i), i=401, 800), (ids(i), i=801, 1200), &
    (ids(i), i=1201, 1600), (ids(i), i=1601, 2000), (ids(i), i=2001, 2400)
if (i /= 2401) error stop 24
do i = 1, 2400
    if (ids(i) /= i) error stop 25
end do
close(lu)
print *, 'ok'
end program
