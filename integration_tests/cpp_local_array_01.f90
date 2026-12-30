program cpp_local_array_01
! local arrays with a size known at run time, and logical local arrays
implicit none
integer :: total

call sum_even(1000, total)
if (total /= 250500) error stop 1
call sum_even(0, total)
if (total /= 0) error stop 2
print *, "ok"

contains

subroutine sum_even(n, total)
integer, intent(in) :: n
integer, intent(out) :: total
integer :: values(n), table(2, n), i
logical :: even(n), flags(2)

do i = 1, n
    values(i) = i
    table(1, i) = -i
    table(2, i) = 2*i
    even(i) = mod(i, 2) == 0
end do
flags(1) = .true.
flags(2) = .false.
total = 0
do i = 1, n
    if (even(i) .and. flags(1)) total = total + values(i)
    if (flags(2)) total = -1
    if (table(1, i) + table(2, i) /= i) error stop 3
end do
end subroutine

end program
