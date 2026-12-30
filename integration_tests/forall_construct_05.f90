program forall_construct_05
! FORALL with array constructors that use the index
implicit none
integer :: a(4), g(3, 4), h(3, 4), i, j

a = [1, 2, 3, 4]
forall (i = 1:3)
    g(i, :) = [(i*j, j = 1, 4)]
    h(i, :) = [i, g(4 - i, 2), a(i:i + 1)]
end forall
do i = 1, 3
    do j = 1, 4
        if (g(i, j) /= i*j) error stop 1
    end do
    if (h(i, 1) /= i .or. h(i, 2) /= 2*(4 - i)) error stop 2
    if (h(i, 3) /= i .or. h(i, 4) /= i + 1) error stop 3
end do
forall (i = 1:3) h(i, :) = [(h(4 - i, j) + i, j = 1, 4)]
do i = 1, 3
    if (h(i, 1) /= 4 .or. h(i, 2) /= 3*i) error stop 4
    if (h(i, 3) /= 4 .or. h(i, 4) /= 5) error stop 5
end do
print *, "ok"
end program
