program findloc_back_01
! FINDLOC of a constant array with a BACK that is not constant, or absent
implicit none
integer, parameter :: a(4) = [1, 2, 1, 3]
logical, parameter :: m(4) = [.true., .true., .false., .true.]
character(len=2), parameter :: c(3) = ["ab", "cd", "ab"]
logical :: back
integer :: i
do i = 0, 1
    back = i == 1
    if (findloc(a, 1, 1, back=back) /= 1 + 2 * i) error stop 1
    if (findloc(a, 1, 1, m, back=back) /= 1) error stop 2
    if (findloc([1.0, 2.0, 1.0], 1.0, 1, back=back) /= 1 + 2 * i) error stop 3
    if (findloc(c, "ab", 1, back=back) /= 1 + 2 * i) error stop 4
    if (any(findloc(a, 1, back=back) /= [1 + 2 * i])) error stop 5
    if (optional_back(back) /= 1 + 2 * i) error stop 6
end do
if (optional_back() /= 1) error stop 7

contains

integer function optional_back(back)
logical, intent(in), optional :: back
integer :: r(1)
r = findloc([4, 2, 4, 1], 4, back=back)
optional_back = r(1)
end function

end program
