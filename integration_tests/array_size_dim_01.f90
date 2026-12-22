program array_size_dim_01
implicit none

integer :: i, a(3,4,5), b(4,5)
integer(8) :: size_a8, size_b8
integer(4) :: size_a4, size_b4

i = 3
size_a4 = size(a, dim=i, kind=4)

i = 2
size_b4 = size(b, dim=i, kind=4)

size_a8 = size(a, kind=8)

i = 1
size_b8 = size(b, dim=i, kind=8)

if (size_a4 /= 5_4) error stop
if (size_b4 /= 5_4) error stop
if (size_a8 /= 60_8) error stop
if (size_b8 /= 4_8) error stop
i = 2
if (size(b, i) /= 5) error stop

end program