program forall_construct_04
! FORALL constructs and statements for the backends without a FORALL
implicit none
integer :: a(6), b(6), i, n

n = 6
do i = 1, 6
    a(i) = i
    b(i) = 10*i
end do

! both arrays are reversed in place
forall (i = 1:n)
    a(i) = a(7 - i)
    b(i) = b(7 - i)
end forall
do i = 1, 6
    if (a(i) /= 7 - i) error stop 1
    if (b(i) /= 10*(7 - i)) error stop 2
end do

! a mask that the first statement changes
forall (i = 1:n, a(i) > 2)
    a(i) = 0
    b(i) = b(i) + i
end forall
do i = 1, 6
    if (i <= 4) then
        if (a(i) /= 0 .or. b(i) /= 70 - 9*i) error stop 3
    else
        if (a(i) /= 7 - i .or. b(i) /= 70 - 10*i) error stop 4
    end if
end do

! statements
forall (i = 1:n) a(i) = i
forall (i = 1:n, i > 3) a(i) = a(i - 3)
do i = 1, 3
    if (a(i) /= i .or. a(i + 3) /= i) error stop 5
end do
print *, "ok"
end program
