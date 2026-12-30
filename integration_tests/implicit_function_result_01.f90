! The result of a function without a type declaration has the implicit type of
! its name, including the kind or the character length.
function zdouble(z)
implicit complex(8) (z)
zdouble = 2*z
end function

function cthird(x)
implicit complex(8) (c)
real(8) x
cthird = cmplx(x, -x, 8)/3
end function

function ibig(i)
implicit integer(8) (i)
ibig = i*1000000_8
end function

function nsmall(n)
implicit integer(2) (n)
nsmall = n + 1_2
end function

function dthird(d)
implicit real(8) (d)
dthird = d/3
end function

function word(n)
implicit character(5) (w)
word = 'abcdefg'(n:)
end function

function one(n)
implicit character (o)
other = char(n + 96)//'z'
one = other
end function

function three(n)
implicit character(len=2 + 1) (t)
three = 'abcdefg'(n:)
end function

function lpos(x)
implicit logical (l)
lpos = x > 0
end function

program implicit_function_result_01
complex(8) zdouble, cthird
integer(8) ibig
integer(2) nsmall
real(8) dthird
character(5) word
character one
character(3) three
logical lpos
if (abs(zdouble((1.5d0, -2.25d0)) - (3d0, -4.5d0)) > 1d-14) error stop
if (abs(cthird(1d0)*3 - (1d0, -1d0)) > 1d-14) error stop
if (ibig(3000000000_8) /= 3000000000000000_8) error stop
if (nsmall(4_2) /= 5) error stop
if (abs(dthird(1d0)*3 - 1) > 1d-14) error stop
if (word(1) /= 'abcde' .or. word(4) /= 'defg') error stop
if (one(3) /= 'c' .or. len(one(3)) /= 1) error stop
if (three(2) /= 'bcd') error stop
if (.not. lpos(1.) .or. lpos(-1.)) error stop
end program
