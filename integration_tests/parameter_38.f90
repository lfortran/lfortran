module parameter_38_mod
    implicit none
    integer, parameter :: nl = 4
    real :: mod_arr(nl)
    parameter (mod_arr = 0.0)
end module parameter_38_mod

program parameter_38
    use parameter_38_mod, only: nl, mod_arr
    implicit none

    type :: pt
        integer :: x
        real :: y
    end type pt

    real :: a(nl)
    parameter (a = 0.0)

    real(8) :: r8(3)
    parameter (r8 = 1.5)

    real :: r_from_i(3)
    parameter (r_from_i = 2)

    integer :: i_from_r(3)
    parameter (i_from_r = 3.9)

    integer(8) :: i8(2)
    parameter (i8 = 7)

    complex :: c4(2)
    parameter (c4 = 1.5)

    complex :: c4i(2)
    parameter (c4i = 2)

    complex(8) :: c8(2)
    parameter (c8 = (1.0, -2.0))

    real :: mat(2, 3)
    parameter (mat = -1.25)

    integer :: nondef(-1:2)
    parameter (nondef = 42)

    logical :: flags(3)
    parameter (flags = .true.)

    character(len=4) :: strs(2)
    parameter (strs = 'hi')

    character(len=*) :: astr(2)
    parameter (astr = 'abc')

    real, parameter :: base = 2.5
    real :: from_param(3)
    parameter (from_param = base)

    type(pt) :: pts(2)
    parameter (pts = pt(10, 2.5))

    if (any(mod_arr /= 0.0)) error stop
    if (size(a) /= 4) error stop
    if (any(a /= 0.0)) error stop
    if (any(abs(r8 - 1.5d0) > 1.0d-12)) error stop
    if (any(r_from_i /= 2.0)) error stop
    if (any(i_from_r /= 3)) error stop
    if (any(i8 /= 7_8)) error stop
    if (any(c4 /= (1.5, 0.0))) error stop
    if (any(c4i /= (2.0, 0.0))) error stop
    if (any(abs(c8 - (1.0d0, -2.0d0)) > 1.0d-12)) error stop
    if (any(shape(mat) /= [2, 3])) error stop
    if (any(mat /= -1.25)) error stop
    if (lbound(nondef, 1) /= -1 .or. ubound(nondef, 1) /= 2) error stop
    if (any(nondef /= 42)) error stop
    if (.not. all(flags)) error stop
    if (strs(1) /= 'hi  ' .or. strs(2) /= 'hi  ') error stop
    if (len(astr) /= 3 .or. astr(1) /= 'abc' .or. astr(2) /= 'abc') error stop
    if (any(from_param /= 2.5)) error stop
    if (pts(1)%x /= 10 .or. pts(2)%x /= 10) error stop
    if (pts(1)%y /= 2.5 .or. pts(2)%y /= 2.5) error stop

    print *, "ok"
end program parameter_38
