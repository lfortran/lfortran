program do_concurrent_49
! A scalar one iteration of a parallel loop defines keeps the value of that
! iteration when only declarations evaluated after the loop read it: those
! of a BLOCK construct after the loop, and those of a procedure the main
! program contains and calls after the loop (a local array, the result of
! a function, a dummy argument, and a BLOCK construct in the procedure).
implicit none
integer, parameter :: n = 4096
integer :: k1, k2, k3, k4, k5, i, b(n), nbad
real :: a(10)

k1 = 1
do concurrent (i = 1:n)
    if (i == 7) k1 = 5
    b(i) = i
end do
call check()
block
    real :: w(k1)
    character(len=k1) :: s
    if (size(w) /= 5) error stop 1
    if (len(s) /= 5) error stop 2
end block

k2 = 1
k3 = 1
k4 = 1
k5 = 1
do concurrent (i = 1:n)
    if (i == 13) k2 = 3
    if (i == 17) k3 = 4
    if (i == 19) k4 = 6
    if (i == 23) k5 = 7
    b(i) = i
end do
call check()
call local_array()
if (size(result_array()) /= 4) error stop 4
a = 0
call dummy_array(a)
call block_array()
print *, "ok"

contains

subroutine check()
integer :: j
nbad = 0
do j = 1, n
    if (b(j) /= j) nbad = nbad + 1
end do
if (nbad /= 0) error stop 10
end subroutine

subroutine local_array()
real :: w(k2)
if (size(w) /= 3) error stop 3
end subroutine

function result_array() result(r)
real :: r(k3)
r = 1
end function

subroutine dummy_array(c)
real, intent(in) :: c(k4)
if (size(c) /= 6) error stop 5
end subroutine

subroutine block_array()
block
    real :: w(k5)
    if (size(w) /= 7) error stop 6
end block
end subroutine

end program
