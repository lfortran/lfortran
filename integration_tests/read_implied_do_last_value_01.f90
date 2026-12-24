program read_implied_do_last_value_01
! The variable of several implied DO loops of one READ keeps the value from
! the last loop, for loops with constant and with run-time bounds.
implicit none
integer :: lu, i, j, last, two(2), many(9), grid(3, 4)
character(len=40) :: line
character(len=4) :: codes(2)
real :: x

last = 7
line = '  4  8 12 16 20 24 28 32 36 40 44 48'

! Formatted
many = 0
read(line, '(9i3)') (two(i), i=1, 2), (many(i), i=1, last)
if (i /= 8) error stop 1
if (any(two /= [4, 8])) error stop 2
if (any(many /= [12, 16, 20, 24, 28, 32, 36, 0, 0])) error stop 3

! List-directed, the last loop runs backwards
many = 0
read(line, *) (two(i), i=1, 2), x, (many(i), i=last, 2, -1)
if (i /= 1 .or. x /= 12.0) error stop 4
if (any(many /= [0, 36, 32, 28, 24, 20, 16, 0, 0])) error stop 5

! Substrings
codes = '....'
read(line, *) (codes(i)(2:3), i=1, 2), (many(i), i=1, last)
if (i /= 8 .or. any(many(1:7) /= [12, 16, 20, 24, 28, 32, 36])) error stop 14
if (any(codes /= ['.4 .', '.8 .'])) error stop 15

! The variable of a nested loop
grid = 0
read(line, *) (two(j), j=1, 2), ((grid(j, i), j=1, 3), i=2, last - 4)
if (i /= 4 .or. j /= 4) error stop 6
if (any(grid(:, 2:3) /= reshape([12, 16, 20, 24, 28, 32], [3, 2]))) error stop 7

! A last loop without iterations
read(line, *) (two(i), i=1, 2), (many(i), i=last, 5)
if (i /= 7) error stop 8

! Unformatted
open(newunit=lu, status='scratch', form='unformatted')
write(lu) [3, 6, 9, 12, 15, 18, 21, 24, 27]
rewind(lu)
read(lu) (two(i), i=2, 1, -1), (many(i), i=1, last)
if (i /= 8) error stop 9
if (any(two /= [6, 3]) .or. any(many(1:7) /= [9, 12, 15, 18, 21, 24, 27])) error stop 10
! Array sections as items of the first loop
grid = 0
rewind(lu)
read(lu) (grid(3:1:-2, i), i=1, 2), (many(j), j=1, last - 2)
if (i /= 3 .or. j /= 6) error stop 11
if (any(grid(:, 1:2) /= reshape([6, 0, 3, 12, 0, 9], [3, 2]))) error stop 12
if (any(many(1:5) /= [15, 18, 21, 24, 27])) error stop 13
close(lu)
print *, 'ok'
end program
