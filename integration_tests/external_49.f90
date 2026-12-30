! A symbol `f_` that is local to a scope which references the external
! procedure `f`, whose external name is `f_` with --mangle-underscore-external
integer function twice(n)
implicit none
integer, intent(in) :: n
twice = 2*n
end function

! The wrapper of BLAS functions such as `zdotc` in TurboRVB
integer function twice_(n)
implicit none
integer, intent(in) :: n
integer, external :: twice
twice_ = twice(n) + 1
end function

subroutine increase(n)
implicit none
integer, intent(inout) :: n
n = n + 1
end subroutine

! A dummy argument and local variables
subroutine arguments(increase_, twice_)
implicit none
integer, intent(inout) :: increase_
integer, intent(out) :: twice_
integer :: increase__
interface
    subroutine increase(n)
    integer, intent(inout) :: n
    end subroutine
    integer function twice(n)
    integer, intent(in) :: n
    end function
end interface
increase__ = 5
call increase(increase_)
call increase(increase__)
twice_ = twice(increase_) + increase__
end subroutine

! An internal procedure, and an interface in one that accesses the variable of its host
subroutine internal(res)
implicit none
integer, intent(out) :: res(2)
integer, external :: twice
integer :: increase_
increase_ = 7
res(1) = twice(10) + twice_(10)
res(2) = host()
contains
    integer function twice_(n)
    integer, intent(in) :: n
    twice_ = 100*n
    end function
    integer function host()
    external :: increase
    call increase(increase_)
    host = increase_
    end function
end subroutine

! A BIND(C) interface without NAME=, whose binding label is its own name
! and also the external name of `add_five`
subroutine binding_label(res)
implicit none
integer, intent(out) :: res
interface
    subroutine add_five_(n) bind(c)
    use iso_c_binding, only: c_int
    integer(c_int), intent(inout) :: n
    end subroutine
end interface
external :: add_five
res = 3
call add_five(res)
call add_five_(res)
end subroutine

program external_49
implicit none
integer, external :: twice, twice_
integer :: increase_, k, res(2)
external :: increase
if (twice(4) /= 8) error stop 1
if (twice_(4) /= 9) error stop 2
increase_ = 3
call increase(increase_)
if (increase_ /= 4) error stop 3
k = 1
call arguments(k, increase_)
if (k /= 2) error stop 4
if (increase_ /= 10) error stop 5
call internal(res)
if (res(1) /= 1020) error stop 6
if (res(2) /= 8) error stop 7
call binding_label(k)
if (k /= 13) error stop 9
block
    integer, external :: thrice
    integer :: thrice_
    thrice_ = thrice(5)
    if (thrice_ /= 15) error stop 8
end block
end program

integer function thrice(n)
implicit none
integer, intent(in) :: n
thrice = 3*n
end function
