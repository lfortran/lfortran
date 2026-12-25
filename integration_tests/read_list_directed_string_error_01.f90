program read_list_directed_string_error_01
! An error for an item of a list-directed READ from an internal unit ends the
! statement: the later items keep their values and IOSTAT= the error.
implicit none
character(20) :: s, u(2), key, c(2)
integer :: n, m, ios, i
integer :: a(2)
real :: x
logical :: l
complex :: z

s = '5 !NATOM x'
n = 0; m = 7; key = 'old'
read(s, *, iostat=ios) n, m, key
if (ios <= 0) error stop 1
if (n /= 5 .or. m /= 7) error stop 2
if (key /= 'old') error stop 3

s = 'x9 2 zz'
m = 7; x = 1.5; l = .true.; z = (1.0, 2.0); key = 'old'; c = 'old'; a = 7
read(s, *, iostat=ios) x, m, key
if (ios <= 0 .or. x /= 1.5 .or. m /= 7 .or. key /= 'old') error stop 4
read(s, *, iostat=ios) l, m, key
if (ios <= 0 .or. .not. l .or. m /= 7 .or. key /= 'old') error stop 5
read(s, *, iostat=ios) z, m, key
if (ios <= 0 .or. z /= (1.0, 2.0) .or. m /= 7 .or. key /= 'old') error stop 6

! Array items and implied DO loops
read(s, *, iostat=ios) a, key
if (ios <= 0 .or. any(a /= 7) .or. key /= 'old') error stop 7
read(s, *, iostat=ios) m, c
if (ios <= 0 .or. m /= 7 .or. any(c /= 'old')) error stop 8
read(s, *, iostat=ios) (a(i), c(i), i = 1, 2)
if (ios <= 0 .or. any(a /= 7) .or. any(c /= 'old')) error stop 9

! A character array as the unit
u(1) = '5 x9'
u(2) = '6 zz'
read(u, *, iostat=ios) n, m, key
if (ios <= 0 .or. n /= 5 .or. m /= 7 .or. key /= 'old') error stop 10

! ERR= takes the error, also when a later item would have a value
read(s, *, err=10, end=20) m, key
error stop 11
20 error stop 12
10 if (m /= 7 .or. key /= 'old') error stop 13

print *, "PASS"
end program
