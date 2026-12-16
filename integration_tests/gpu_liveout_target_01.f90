! A scalar with the target attribute that one iteration of a do concurrent
! defines keeps that value after the loop, also where it is read through a
! pointer associated with it (lfortran/lfortran#15906).
program gpu_liveout_target_01
implicit none
integer, target :: s
integer, pointer :: q
integer :: a(4), i
q => s
s = 0
do concurrent (i = 1:4)
    if (i == 3) s = 7
    a(i) = i
end do
print *, q
if (q /= 7) error stop 1
if (any(a /= [1, 2, 3, 4])) error stop 2
end program
