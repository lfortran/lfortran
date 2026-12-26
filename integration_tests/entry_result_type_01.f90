! The undeclared result of an ENTRY of a function has the implicit type of its
! own name, not the type of the function.
double precision function half(x)
double precision x
half = x/2
return
entry nfloor(x)
nfloor = int(x)
return
entry ratio(x)
ratio = real(x)/4
return
entry kount(k)
kount = 3*k + 1
end function

integer function level(x)
implicit complex (c)
level = nint(x)
return
entry shift(x)
shift = x + 0.25
return
entry cplane(x)
cplane = cmplx(x, -x)
end function

function word(n)
implicit character (w)
word = char(n + 96)//'z'
return
entry wnext(n)
wnext = char(n + 97)//'z'
end function

program entry_result_type_01
double precision half
integer level
complex cplane
character word, wnext
if (abs(half(3d0) - 1.5d0) > 1d-12) error stop
if (nfloor(7.75d0) /= 7 .or. nfloor(7.75d0)/2 /= 3) error stop
if (abs(ratio(3d0) - 0.75) > 1e-6) error stop
if (kount(4) /= 13) error stop
if (level(2.75) /= 3) error stop
if (abs(shift(1.5) - 1.75) > 1e-6) error stop
if (abs(cplane(2.) - (2., -2.)) > 1e-6) error stop
if (word(3) /= 'c' .or. wnext(3) /= 'd') error stop
end program
