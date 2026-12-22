! ITIME is a GNU extension intrinsic subroutine.
program itime_01
implicit none
integer :: ia(3), dt1(8), dt2(8)
integer, allocatable :: ib(:)
logical :: match1, match2

! 1. Positional argument with fixed-size array, bracketed by date_and_time
ia = -1
call date_and_time(values=dt1)
call itime(ia)
call date_and_time(values=dt2)

if (ia(1) < 0 .or. ia(1) > 23) error stop 1
if (ia(2) < 0 .or. ia(2) > 59) error stop 2
if (ia(3) < 0 .or. ia(3) > 59) error stop 3

match1 = (ia(1) == dt1(5) .and. ia(2) == dt1(6) .and. ia(3) == dt1(7))
match2 = (ia(1) == dt2(5) .and. ia(2) == dt2(6) .and. ia(3) == dt2(7))
if (.not. (match1 .or. match2)) error stop 4

! 2. Keyword argument
ia = -1
call date_and_time(values=dt1)
call itime(values=ia)
call date_and_time(values=dt2)

if (ia(1) < 0 .or. ia(1) > 23) error stop 5
if (ia(2) < 0 .or. ia(2) > 59) error stop 6
if (ia(3) < 0 .or. ia(3) > 59) error stop 7

match1 = (ia(1) == dt1(5) .and. ia(2) == dt1(6) .and. ia(3) == dt1(7))
match2 = (ia(1) == dt2(5) .and. ia(2) == dt2(6) .and. ia(3) == dt2(7))
if (.not. (match1 .or. match2)) error stop 8

! 3. Allocatable array
allocate(ib(3))
ib = -1
call date_and_time(values=dt1)
call itime(ib)
call date_and_time(values=dt2)

if (ib(1) < 0 .or. ib(1) > 23) error stop 9
if (ib(2) < 0 .or. ib(2) > 59) error stop 10
if (ib(3) < 0 .or. ib(3) > 59) error stop 11

match1 = (ib(1) == dt1(5) .and. ib(2) == dt1(6) .and. ib(3) == dt1(7))
match2 = (ib(1) == dt2(5) .and. ib(2) == dt2(6) .and. ib(3) == dt2(7))
if (.not. (match1 .or. match2)) error stop 12

print *, "ok"
end program itime_01
