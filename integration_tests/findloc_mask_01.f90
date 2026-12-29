module findloc_mask_01_mod
implicit none
integer, parameter :: a(4) = [1, 2, 1, 3]
real, parameter :: x(3) = [1.0, 2.0, 0.5]
real(8), parameter :: d(3) = [1.0d0, 2.0d0, 0.5d0]
character(len=2), parameter :: c(4) = ["ab", "cd", "ab", "x "]
complex, parameter :: z(3) = [(1.0, 1.0), (2.0, 0.0), (1.0, 1.0)]
logical, parameter :: m(4) = [.false., .true., .true., .true.], second(4) = [.false., .true., .false., .false.]
logical, parameter :: yes = .true., no = .false., none(4) = .false., all4(4) = .true.
integer, parameter :: dim1 = 1
logical(1), parameter :: m1(4) = [.false._1, .true._1, .true._1, .true._1]
logical(8), parameter :: m8(4) = [.false._8, .true._8, .true._8, .true._8]
end module

program findloc_mask_01
! FINDLOC in a constant expression with a MASK that is a named constant or an
! expression, and FINDLOC of a constant array with a MASK that is not constant
! or an implied DO
use findloc_mask_01_mod
implicit none
! From the issue
integer, parameter :: e1(1) = findloc(d, 1.0d0, mask=d < 1), e2(1) = findloc([1, 2, 3], 1, mask=[1, 2, 3] > 1)
! A named mask
integer, parameter :: ia(4) = [findloc(a, 1, 1, m), findloc(a, 1, 1, second), findloc(a, 1, m), findloc(a, 3, second)]
integer, parameter :: ra(3) = [findloc(x, 1.0, 1, x > 0.7), findloc(x, 1.0, 1, x < 1), findloc(x, 0.5, 1, x < 1)]
integer, parameter :: ca(3) = [findloc(c, "ab", 1, m), findloc(c, "ab", 1, second), findloc(c, "cd", 1, second)]
integer, parameter :: za(2) = [findloc(z, (1.0, 1.0), 1, m(1:3)), findloc(z, (1.0, 1.0), 1, second(1:3))]
integer, parameter :: ka(2) = [findloc(a, 1, 1, m1), findloc(a, 1, 1, m8)]
integer, parameter :: short(2) = [findloc(c, "x", 1, second), findloc(c, "a", 1, m)]
integer, parameter :: ex(2) = [findloc(a, 1, 1, .not. m), findloc(a, 1, 1, m .and. a < 2)]
! BACK=
integer, parameter :: ba(3) = [findloc(a, 1, 1, m, back=.true.), findloc(a, 1, 1, .not. m, back=.true.), &
    findloc(c, "ab", 1, second, back=.true.)]
! A scalar mask
integer, parameter :: sa(6) = [findloc(a, 3, 1, .true.), findloc(a, 3, 1, .false.), findloc(a, 3, 1, yes), &
    findloc(a, 3, 1, no), findloc(a, 1, 1, yes, back=.true.), findloc(c, "x ", 1, yes)]
integer, parameter :: sr(2) = [findloc(a, 3, .false.), findloc(a, 3, no)]
integer, parameter :: br(3) = [findloc(a, 1, 1, none), findloc(a, 3, 1, all4), findloc(c, "cd", 1, none)]
integer(8), parameter :: k8 = findloc(a, 1, 1, m, 8)
integer, parameter :: one(2) = [findloc([5], 5, 1, [.false.]), findloc([5], 5, 1, [.true.])]
! DIM= as a named constant
integer, parameter :: da(3) = [findloc(a, 1, dim1), findloc(a, 1, dim1, m), findloc(c, "ab", dim=dim1, mask=m)]
logical :: v(4), s
integer :: w(4), n
integer :: i, r(1)

if (e1(1) /= 0 .or. e2(1) /= 0) error stop 1
if (any(ia /= [3, 0, 3, 0])) error stop 2
if (any(ra /= [1, 0, 3])) error stop 3
if (any(ca /= [3, 0, 2])) error stop 5
if (any(za /= [3, 0])) error stop 6
if (any(ka /= [3, 3])) error stop 7
if (any(short /= [0, 0])) error stop 8
if (any(ex /= [1, 3])) error stop 9
if (any(ba /= [3, 1, 0])) error stop 10
if (any(sa /= [4, 0, 4, 0, 3, 4])) error stop 11
if (any(sr /= [0, 0])) error stop 12
if (any(br /= [0, 4, 0])) error stop 13
if (k8 /= 3 .or. any(one /= [0, 1])) error stop 14
if (any(da /= [1, 3, 3])) error stop 26
if (findloc(a, 1, dim1, m) /= 3) error stop 27
! A mask that is not constant: evaluated at run time
do i = 1, 4
    v = m
    v(i) = .false.
    if (findloc(a, 1, 1, v) /= merge(0, 3, i == 3)) error stop 15
    if (findloc(x, 0.5, 1, v(2:4)) /= merge(0, 3, i == 4)) error stop 16
    if (findloc(c, "ab", 1, v) /= merge(0, 3, i == 3)) error stop 18
    r = findloc(a, 1, v)
    if (r(1) /= merge(0, 3, i == 3)) error stop 19
    if (findloc(a, 1, 1, a > i) /= 0) error stop 20
    if (findloc(a, i, 1, a >= i, back=.true.) /= merge(0, merge(3, merge(2, 4, i == 2), i == 1), i == 4)) error stop 21
end do
do i = 0, 1
    s = i == 1
    if (findloc(a, 3, 1, s) /= 4 * i) error stop 22
end do
! An array constructor with one item as mask: an implied DO, or an array
w = a
n = 4
if (findloc([3, 1, 3], 3, 1, [(mod(i, 2) == 1, i = 1, 3)]) /= 1) error stop 28
if (findloc([3, 1, 3], 3, 1, [(i > 1, i = 1, 3)]) /= 3) error stop 29
if (findloc(a, 1, 1, [(i < 4, i = 1, 4)], back=.true.) /= 3) error stop 30
if (findloc(c, "ab", 1, [(i > 1, i = 1, 4)]) /= 3) error stop 31
if (any(findloc(a, 1, [(i == 2, i = 1, 4)]) /= [0])) error stop 32
if (findloc(w, 1, 1, [(i > 1, i = 1, 4)]) /= 3) error stop 33
if (any(findloc(w, 1, [(i > 1, i = 1, n)]) /= [3])) error stop 34
v = m
if (findloc(a, 1, 1, [v]) /= 3 .or. findloc(w, 1, 1, [v]) /= 3) error stop 35
if (maxloc([3, 1, 3], 1, [(i > 1, i = 1, 3)]) /= 3) error stop 36
if (maxloc(w, 1, [(i < 4, i = 1, 4)]) /= 2) error stop 37
if (any(minloc(w, [(i > 1, i = 1, 4)]) /= [3])) error stop 38
if (masked(m) /= 3 .or. masked() /= 1) error stop 25

contains

integer function masked(mask)
logical, intent(in), optional :: mask(4)
masked = findloc(a, 1, 1, mask)
end function

end program
