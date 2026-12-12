subroutine do_concurrent_43_sub(n)
implicit none
integer, intent(in) :: n
integer :: i, b(100)
integer :: cv
common /do_concurrent_43_blk/ cv
do concurrent (i = 1:n)
    b(i) = i
    if (i == 6) cv = b(i) + 100
end do
end subroutine

subroutine do_concurrent_43_show(cv2)
implicit none
integer, intent(out) :: cv2
integer :: cv
common /do_concurrent_43_blk2/ cv
cv2 = cv
end subroutine

program do_concurrent_43
! A variable of a common block that one iteration defines is read after the
! loop by another procedure, which declares the same common block: the
! value of the iteration reaches the variable.
implicit none
integer :: cv, i, n, cv2, b(8)
common /do_concurrent_43_blk/ cv
integer :: cw
common /do_concurrent_43_blk2/ cw

cv = -1
call do_concurrent_43_sub(50)
print *, cv
if (cv /= 106) error stop 1

n = 8
cw = -1
do concurrent (i = 1:n)
    if (i == 2) cw = 20
    b(i) = i
end do
call do_concurrent_43_show(cv2)
print *, cv2
if (cv2 /= 20) error stop 2
print *, "ok"
end program
