program read_list_directed_complex_blanks_01
! A list-directed READ of a parenthesized complex constant whose blanks make it
! longer than the reader's buffer must succeed: blanks around the parts of a
! complex constant are insignificant (F2018 13.10.3.1).
implicit none
integer :: u, ios
complex :: z
complex(8) :: z8

open(newunit=u, status='scratch')
write(u, '(a)') '(' // repeat(' ', 250) // '1.0, 2.0)'
write(u, '(a)') '(' // repeat(' ', 250) // '3.0d0, 4.0d0' // repeat(' ', 250) // ')'
rewind(u)

z = 0
read(u, *, iostat=ios) z
if (ios /= 0 .or. z /= (1.0, 2.0)) error stop 1

z8 = 0
read(u, *, iostat=ios) z8
if (ios /= 0 .or. z8 /= (3.0d0, 4.0d0)) error stop 2

close(u)
print *, 'ok'
end program
