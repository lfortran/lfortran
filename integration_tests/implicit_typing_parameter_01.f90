program implicit_typing_parameter_01
! A named constant without a type declaration has the implicit type of its
! name, and its value is converted to that type.
implicit complex(8) (c), character(5) (s), logical (l), real(8) (d)
parameter (czero = (1d0, 2d0), short = 'ab', lflag = .true., dval = 1, cthree = 3)
parameter (nval = 2.75, xval = 2)
! a type declaration may follow if it confirms the implicit type
parameter (nsize = 5, clast = (3d0, 4d0))
integer nsize
complex(8) clast
integer :: work(nsize)
if (kind(czero) /= 8) error stop
if (real(czero) /= 1d0 .or. aimag(czero) /= 2d0) error stop
if (len(short) /= 5) error stop
if (short//'|' /= 'ab   |') error stop
if (.not. lflag) error stop
if (kind(dval) /= 8 .or. dval /= 1d0) error stop
if (real(cthree) /= 3d0 .or. aimag(cthree) /= 0d0) error stop
if (nval /= 2 .or. nval/4 /= 0) error stop
if (kind(xval) /= 4 .or. xval/4 /= 0.5) error stop
if (size(work) /= 5) error stop
if (real(clast) /= 3d0 .or. aimag(clast) /= 4d0) error stop
end program
