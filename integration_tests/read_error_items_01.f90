program read_error_items_01
! When an item of a list-directed or unformatted READ fails, the rest of the
! items are not read: they keep their values and IOSTAT= reports the error.
implicit none
integer :: n1, n2, i, ios, a(3), b(2), m(2,2)
integer(8) :: ios8, i8
real :: r
double precision :: d
logical :: l, ls(4)
complex :: z
character(20) :: key, keys(2), msg

open(10, status='scratch', form='formatted')
write(10,'(a)') 'PSF', '', '   5 !NATOM', '  1 AA 2', '  2 BB 3', '  7 8 !NGRP'
rewind(10)
read(10,*) key
key = 'old'
read(10,*,iostat=ios) n1, n2, key
if (ios <= 0) error stop 1
if (n1 /= 5 .or. key /= 'old') error stop 2
backspace(10)
read(10,*,iostat=ios) n1, key
if (ios /= 0 .or. n1 /= 5 .or. key /= '!NATOM') error stop 3
read(10,*) n1, key, n2
if (n1 /= 1 .or. key /= 'AA' .or. n2 /= 2) error stop 4

! Every type of item, before and after the error
call put('x 2 3.5 4.5 T (6.0,7.0) k 8 9 a b')
call init()
read(10,*,iostat=ios) n1, i8, r, d, l, z, key, b, keys
call check(ios)
call kept()
call put('x 2 3.5 4.5 T (6.0,7.0) k 8 9 a b')
call init()
read(10,*,iostat=ios) r, i8, d, l, z, key, b, keys
if (ios <= 0) error stop 5
r = -3
call check(ios)
call kept()
call put('x 2 3.5 4.5 F (6.0,7.0) k 8 9 a b')
call init()
read(10,*,iostat=ios) l, i8, r, d, z, key, b, keys
l = .false.
call check(ios)
call kept()
call put('(1.0 2.0) 2 3.5 4.5 T k 8 9 a b')
call init()
read(10,*,iostat=ios) z, i8, r, d, l, key, b, keys
z = (-5, -6)
call check(ios)
call kept()

! Whole array, and implied-do lists
call put('1 x 3 k')
call init()
read(10,*,iostat=ios) a, key
call check(ios)
call kept()
if (a(1) /= 1 .or. a(3) /= -1) error stop 6
call put('1 x 3 k')
call init()
read(10,*,iostat=ios) (a(i), i = 1, 3)
call check(ios)
if (a(1) /= 1 .or. a(3) /= -1) error stop 25
call put('1 2 x 4 k')
call init()
m = -1
read(10,*,iostat=ios) (a(i), m(i,1), i = 1, 2), key
call check(ios)
call kept()
if (a(1) /= 1 .or. m(1,1) /= 2 .or. m(2,1) /= -1) error stop 7
call put('1 x 3 4')
ls = [.true., .false., .true., .false.]
read(10,*,iostat=ios) (a(i), ls(2*i-1), ls(2*i), i = 1, 2)
if (ios <= 0) error stop 26
if (.not. ls(1) .or. ls(2) .or. .not. ls(3) .or. ls(4)) error stop 27
call put('1,,,2,,F')
read(10,*) (a(i), ls(2*i-1), ls(2*i), i = 1, 2)
if (.not. ls(1) .or. ls(2) .or. .not. ls(3) .or. ls(4)) error stop 28

! The bound of the implied DO is the item that fails
call put('x 1 2 3 4')
call init()
n1 = 1000
read(10,*,iostat=ios) n1, (a(i), m(i,1), i = 1, n1)
if (ios <= 0 .or. any(a /= -1)) error stop 29

! IOSTAT= of another kind, IOMSG=, and ERR= without IOSTAT=
call put('x 2 k')
call init()
msg = ' '
read(10,*,iostat=ios8,iomsg=msg) n1, i8, key
call check(int(ios8))
call kept()
if (msg == ' ') error stop 8
call put('x 2 k')
call init()
read(10,*,err=100) n1, i8, key
error stop 9
100 call check(1)
call kept()

! The end of the file is still the end of the file
rewind(10)
write(10,'(a)') '1'
rewind(10)
call init()
read(10,*,iostat=ios) n1, i8, key
if (ios /= -1) error stop 10
if (n1 /= 1) error stop 11
call kept()
close(10)

! Unformatted: a record that is too short for the array
open(10, status='scratch', form='unformatted')
write(10) 1, 2
write(10) 3, 4
rewind(10)
call init()
read(10,iostat=ios) a, n1
if (ios <= 0) error stop 12
if (n1 /= -7) error stop 13
read(10,iostat=ios) n1
if (ios /= 0 .or. n1 /= 3) error stop 14
close(10)

contains

    subroutine put(record)
    character(*), intent(in) :: record
    rewind(10)
    write(10,'(a)') record, 'next 7'
    rewind(10)
    end subroutine

    subroutine check(stat)
    integer, intent(in) :: stat
    character(10) :: word
    integer :: k
    if (stat <= 0) error stop 15
    read(10,*) word, k
    if (word /= 'next' .or. k /= 7) error stop 16
    end subroutine

    subroutine init()
    n1 = -7
    a = -1
    i8 = -2
    r = -3
    d = -4
    l = .false.
    z = (-5, -6)
    key = 'old'
    b = -8
    keys = 'older'
    end subroutine

    subroutine kept()
    if (i8 /= -2) error stop 17
    if (r /= -3) error stop 18
    if (d /= -4) error stop 19
    if (l) error stop 20
    if (z /= (-5, -6)) error stop 21
    if (key /= 'old') error stop 22
    if (any(b /= -8)) error stop 23
    if (any(keys /= 'older')) error stop 24
    end subroutine

end program
