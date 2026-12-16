program allocate_deferred_len_string_01
! Scalar allocate of an allocatable character variable (#16263)
implicit none
character(len=:), allocatable :: s, t, u, a, b, d
character(len=6), allocatable :: f
integer :: n

allocate(character(len=5) :: s)
if (len(s) /= 5) error stop
s = "hi"
if (len(s) /= 2) error stop
if (s /= "hi") error stop

n = 3
allocate(character(len=2*n+1) :: t)
if (len(t) /= 7) error stop
t = "abcdefg"
if (t /= "abcdefg") error stop

allocate(u, source="xyz")
if (len(u) /= 3) error stop
if (u /= "xyz") error stop

allocate(f)
if (len(f) /= 6) error stop

allocate(character(len=4) :: a, b)
if (len(a) /= 4) error stop
if (len(b) /= 4) error stop

allocate(d, mold=s)
if (len(d) /= 2) error stop
end program
