! ITIME is a GNU extension intrinsic subroutine.
program itime_01
implicit none
integer :: ia(3), dt1(8), dt2(8)
integer, allocatable :: ib(:)

! 1. Positional argument with fixed-size array, bracketed by date_and_time
ia = -1
call date_and_time(values=dt1)
call itime(ia)
call date_and_time(values=dt2)

if (ia(1) < 0 .or. ia(1) > 23) error stop 1
if (ia(2) < 0 .or. ia(2) > 59) error stop 2
if (ia(3) < 0 .or. ia(3) > 59) error stop 3
if (.not. in_window(ia, dt1, dt2)) error stop 4

! 2. Keyword argument
ia = -1
call date_and_time(values=dt1)
call itime(values=ia)
call date_and_time(values=dt2)

if (ia(1) < 0 .or. ia(1) > 23) error stop 5
if (ia(2) < 0 .or. ia(2) > 59) error stop 6
if (ia(3) < 0 .or. ia(3) > 59) error stop 7
if (.not. in_window(ia, dt1, dt2)) error stop 8

! 3. Allocatable array
allocate(ib(3))
ib = -1
call date_and_time(values=dt1)
call itime(ib)
call date_and_time(values=dt2)

if (ib(1) < 0 .or. ib(1) > 23) error stop 9
if (ib(2) < 0 .or. ib(2) > 59) error stop 10
if (ib(3) < 0 .or. ib(3) > 59) error stop 11
if (.not. in_window(ib, dt1, dt2)) error stop 12

print *, "ok"

contains

    ! ITIME may read a coarser clock than DATE_AND_TIME (GFortran uses
    ! time(), which can lag clock_gettime() by a few milliseconds), so allow
    ! its time to be up to one second before the first DATE_AND_TIME call.
    ! Times are compared as seconds of the day, modulo midnight.
    logical function in_window(t, d1, d2)
        integer, intent(in) :: t(3), d1(8), d2(8)
        integer :: s, s1, s2
        s = t(1)*3600 + t(2)*60 + t(3)
        s1 = d1(5)*3600 + d1(6)*60 + d1(7)
        s2 = d2(5)*3600 + d2(6)*60 + d2(7)
        in_window = modulo(s - s1 + 1, 86400) <= modulo(s2 - s1 + 1, 86400)
    end function

end program itime_01
