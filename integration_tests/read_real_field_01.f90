! A field that is not a real number is an error for F, E, D and G editing
program read_real_field_01
implicit none
character(12) :: valid(21), invalid(18)
real(8) :: values(21), d
real(4) :: r, a(3)
complex(4) :: z
integer :: i, ios
character(20) :: line
character(8), parameter :: fmts(4) = [character(8) :: &
    "(f12.0)", "(e12.0)", "(d12.0)", "(g12.0)"]

valid = [character(12) :: "", "1.5", "  -1.5", "1.", ".5", "-.5", "+7", &
    "1.5E3", "1.5e+3", "1.5E-3", "1.5+3", "15-1", "1.5D2", "1.5d-2", &
    "1 5", "1.5 E 3", "123456", ".", "1E3", "00012", "-0.25E01"]
values = [0d0, 1.5d0, -1.5d0, 1d0, .5d0, -.5d0, 7d0, &
    1.5d3, 1.5d3, 1.5d-3, 1.5d3, 1.5d0, 1.5d2, 1.5d-2, &
    15d0, 1.5d3, 123456d0, 0d0, 1d3, 12d0, -2.5d0]
invalid = [character(12) :: "WQ_3", "=.2", "REF", "1.5x", "x1.5", "1..5", &
    "1.5.", "1.5E", "1.5E+", "1.5E3.", "1.5EE3", "1.5E+-3", "1.5+", &
    "infin", "nanx", "nan(", "i", "1.5E+10000"]

do i = 1, size(valid)
    read(valid(i), fmts(mod(i, 4) + 1), iostat=ios) r
    if (ios /= 0) error stop 1
    if (abs(r - values(i)) > 1e-6*abs(values(i))) error stop 2
    read(valid(i), fmts(mod(i, 3) + 1), iostat=ios) d
    if (ios /= 0) error stop 3
    if (abs(d - values(i)) > 1d-14*abs(values(i))) error stop 4
end do

do i = 1, size(invalid)
    read(invalid(i), fmts(mod(i, 4) + 1), iostat=ios) r
    if (ios <= 0) error stop 5
    read(invalid(i), fmts(mod(i, 3) + 1), iostat=ios) d
    if (ios <= 0) error stop 6
end do

! Infinities and NaN; look at the bits, which --fast does not assume away
line = "  InF-infinity"
read(line, "(f5.0,f9.0)") r, d
if (transfer(r, 1) /= int(z'7F800000')) error stop 7
if (transfer(d, 1_8) /= ibset(int(z'7FF0000000000000', 8), 63)) error stop 7
line = " nanNaN(12)"
read(line, "(f4.0,f7.0)") r, d
if (ibclr(transfer(r, 1), 31) <= int(z'7F800000')) error stop 8
if (ibclr(transfer(d, 1_8), 63) <= int(z'7FF0000000000000', 8)) error stop 8

! Blanks as zeros
line = "1 .5"
read(line, "(bz,f4.0)") r
if (abs(r - 10.5) > 1e-6) error stop 9
! but not those between an exponent letter and its sign, or a sign and "inf"
line = "1.5E +00"
read(line, "(bz,e8.0)", iostat=ios) r
if (ios /= 0 .or. abs(r - 1.5) > 1e-6) error stop 16
line = " 1.5D  -3"
read(line, "(bz,d9.0)", iostat=ios) d
if (ios /= 0 .or. abs(d - 1.5d-3) > 1d-12) error stop 17
! Here the exponent is 300000
line = "1.5E +3"
read(line, "(bz,f12.0)", iostat=ios) r
if (ios <= 0) error stop 19
line = "- inf"
read(line, "(bz,f5.0)", iostat=ios) r
if (ios /= 0 .or. transfer(r, 1) /= ibset(int(z'7F800000'), 31)) error stop 18

! ERR=, for a scalar, the elements of an array and the parts of a complex item
line = "  head"
read(line, "(f6.0)", err=10) r
error stop 10
10 continue
line = "  1.0  2.0  abc"
read(line, "(3f5.0)", err=20) a
error stop 11
20 continue
if (abs(a(1) - 1) > 1e-6 .or. abs(a(2) - 2) > 1e-6) error stop 12
line = "  1.0  abc"
read(line, "(2f5.0)", err=30) z
error stop 13
30 continue
line = "  1.0  2.0"
read(line, "(2f5.0)", err=40) z
if (abs(z - (1.0, 2.0)) > 1e-6) error stop 14
print *, "ok"
stop
40 error stop 15
end program
