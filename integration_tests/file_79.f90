program file_79
! DELIM= applies only to list-directed and namelist output (12.5.6.8): a
! record written with an explicit format has no delimiters.
implicit none
integer :: u
character(len=20) :: line
character(len=3) :: s

s = 'abc'
open(newunit=u, file='file_79.txt', status='replace', delim='quote')
write(u, '(a)') 'x'
write(u, '(a,i0,a)') 'ab', 5, s
write(u, '(a)') s
close(u)

open(newunit=u, file='file_79.txt', status='old', position='append', &
    delim='apostrophe')
write(u, '(a)') 'y'
close(u)

open(newunit=u, file='file_79.txt', status='old')
read(u, '(a)') line
if (line /= 'x') error stop 1
read(u, '(a)') line
if (line /= 'ab5abc') error stop 2
read(u, '(a)') line
if (line /= 'abc') error stop 3
read(u, '(a)') line
if (line /= 'y') error stop 4
close(u, status='delete')
print *, 'ok'
end program
