program do_concurrent_32
! A variable only one iteration defines keeps, once the loop has run, the
! value that iteration gave it: assigned directly, in an IF in an inner
! loop, and by a procedure through an intent(out) or intent(inout) dummy.
implicit none
integer, parameter :: n = 100000
integer :: i, k, found, inner, got, acc, untouched
real(8) :: b(n)
logical :: flag
complex(8) :: z

found = -1
inner = -1
got = -1
acc = 5
untouched = 42
flag = .false.
z = (0, 0)
do concurrent (i = 1:n)
    if (i == 3) found = i
    do k = 1, 10
        if (i == 70001 .and. k == 4) then
            inner = 100*i + k
        end if
    end do
    if (i == 50000) call set(got, i)
    if (i == 99999) call bump(acc, i)
    if (i == 12345) flag = .true.
    if (i == 777) z = cmplx(i, -i, kind=8)
    if (i == n + 1) untouched = 0
    b(i) = real(i, 8)
end do
if (found /= 3) error stop
if (inner /= 7000104) error stop
if (got /= 150000) error stop
if (acc /= 100004) error stop
if (untouched /= 42) error stop
if (.not. flag) error stop
if (z /= cmplx(777, -777, kind=8)) error stop
do i = 1, n
    if (abs(b(i) - real(i, 8)) > 1d-9) error stop
end do
print *, found, inner, got, acc, untouched, flag, z

contains

pure subroutine set(y, j)
    integer, intent(out) :: y
    integer, intent(in) :: j
    y = 3*j
end subroutine

pure subroutine bump(y, j)
    integer, intent(inout) :: y
    integer, intent(in) :: j
    y = y + j
end subroutine

end program
