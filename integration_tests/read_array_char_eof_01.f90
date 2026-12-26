program read_array_char_eof_01
! At the end of a stream file, a character array element that is not in the
! file keeps its value
implicit none
character(3) :: s(4), b(2,4)
character(3), target :: t(8)
character(3), pointer :: p(:)
integer :: u, stat, i, n
open(newunit=u, status="scratch", form="unformatted", access="stream")
write(u) "abcdef"
n = 4

s = "zzz"
rewind(u)
read(u, iostat=stat) (s(i), i=n,1,-1)
if (stat >= 0 .or. any(s /= ["zzz", "zzz", "def", "abc"])) error stop 1

b = "zzz"
rewind(u)
read(u, iostat=stat) (b(2,i), i=1,4)
if (stat >= 0 .or. any(b(2,:) /= ["abc", "def", "zzz", "zzz"])) error stop 2
if (any(b(1,:) /= "zzz")) error stop 3

t = "zzz"
p => t(2:8:2)
rewind(u)
read(u, iostat=stat) p
if (stat >= 0 .or. any(p /= ["abc", "def", "zzz", "zzz"])) error stop 4
if (any(t(1:7:2) /= "zzz")) error stop 5

s = "zzz"
rewind(u)
read(u, iostat=stat) s
if (stat >= 0 .or. any(s /= ["abc", "def", "zzz", "zzz"])) error stop 6

s = "zzz"
rewind(u)
read(u, iostat=stat) (s(i), i=1,2)
if (stat /= 0 .or. any(s /= ["abc", "def", "zzz", "zzz"])) error stop 7
close(u)
end program
