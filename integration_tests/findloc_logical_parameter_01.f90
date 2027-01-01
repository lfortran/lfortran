program findloc_logical_parameter_01
! FINDLOC of a constant logical array
implicit none
logical, parameter :: a(6) = [.true., .false., .true., .false., .true., .true.]
logical, parameter :: m(6) = [.false., .false., .true., .true., .true., .false.]
logical, parameter :: second(6) = [.false., .true., .false., .false., .false., .false.]
logical(1), parameter :: a1(3) = [.false._1, .true._1, .true._1]
logical(8), parameter :: a8(3) = [.false._8, .true._8, .true._8]
integer, parameter :: r1(1) = findloc(a, .true.), r2(1) = findloc(a, .false.), r3(1) = findloc(a, .true., back=.true.)
integer, parameter :: d(3) = [findloc(a, .false., 1), findloc(a, .false., 1, back=.true.), findloc([.true., .true.], .false., 1)]
integer, parameter :: k(4) = [findloc(a1, .true._1, 1), findloc(a8, .true._8, 1), findloc(a1, .true., 1), &
    findloc(a8, .true._1, 1, back=.true.)]
integer, parameter :: mr(4) = [findloc(a, .true., 1, m), findloc(a, .true., 1, second), findloc(a, .true., 1, m, back=.true.), &
    findloc(a, .false., 1, .not. m)]
logical :: v(6), back
integer :: i
if (r1(1) /= 1 .or. r2(1) /= 2 .or. r3(1) /= 6) error stop 1
if (any(d /= [2, 4, 0])) error stop 2
if (any(k /= [2, 2, 2, 3])) error stop 3
if (any(mr /= [3, 0, 5, 2])) error stop 4
! Arguments that are not constant
do i = 0, 1
    v = m
    v(3) = i == 1
    back = i == 1
    if (findloc(a, .true., 1, v) /= 5 - 2 * i) error stop 5
    if (findloc(a, .true., 1, back=back) /= 1 + 5 * i) error stop 6
    if (findloc(a, back, 1) /= 2 - i) error stop 7
end do
end program
