program arrays_reshape_70
! The shape of reshape is an array constructor with array sections. Its size is
! constant, also when the values are not.
implicit none
integer :: extents(4), numbers(12), i
integer(8) :: wide(3)
integer :: a(3,4), b(6,2), c(2,3,2)

numbers = [(10*i, i=1,12)]
extents = [3, 4, 2, 6]
wide = [2_8, 3_8, 2_8]

! One section, forward, backward and with a stride
a = reshape(numbers, [extents(1:2)])
if (any(a(2,:) /= [20, 50, 80, 110])) error stop 1
b = reshape(numbers, [extents(4:3:-1)])
if (any(b(:,2) /= [70, 80, 90, 100, 110, 120])) error stop 2
if (any(shape(reshape(numbers, [extents(1:3:2)])) /= [3, 2])) error stop 3

! A section between scalars, two sections, a loop over a section and a
! conversion
c = reshape(numbers, [2, extents(1:1), size(extents)/2])
if (c(1,2,2) /= 90) error stop 4
c = 0
c = reshape(numbers, [wide(:2), wide(3:)])
if (c(2,3,1) /= 60) error stop 5
if (c(1,2,2) /= 90) error stop 6
if (any(shape(reshape(numbers, [(extents(3:3), i=1,2)])) /= [2, 2])) error stop 7
a = 0
a = reshape(numbers, [integer(8) :: extents(1:2)])
if (any(a(1,:) /= [10, 40, 70, 100])) error stop 8
a = 0
a = reshape(numbers, [integer(8) :: [extents(1:1)], extents(2)])
if (any(a(3,:) /= [30, 60, 90, 120])) error stop 9
print *, a(:,4)
end program
