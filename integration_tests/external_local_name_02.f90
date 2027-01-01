! More declarations that hide an external function of the host: a component,
! a local array in a `module procedure` body whose submodule declares the
! function, and `procedure(real) :: name` in a contained procedure, which is
! the external function again (#21705).
module external_local_name_02_mod
implicit none
interface
    module subroutine count_up(total)
    integer, intent(out) :: total
    end subroutine
    module function by_host(n) result(answer)
    integer, intent(in) :: n
    integer :: answer
    end function
end interface
end module

submodule (external_local_name_02_mod) external_local_name_02_sub
implicit none
integer, external :: weight
contains
module procedure count_up
    integer :: weight(4)
    weight = [1, 3, 5, 7]
    total = sum(weight) + weight(2)
end procedure
module procedure by_host
    answer = weight(n)
end procedure
end submodule

program external_local_name_02
use external_local_name_02_mod, only: count_up, by_host
implicit none
real, external :: price
type :: item
    integer :: pieces = 6
    real :: price
end type
type(item) :: pen
integer :: total

pen%price = 0.25
if (pen%pieces /= 6 .or. pen%price /= 0.25) error stop 1
if (price(8) /= 12.0) error stop 2
call count_up(total)
if (total /= 19) error stop 3
if (by_host(5) /= 105) error stop 4
if (declared_again(4) /= 7.0) error stop 5
if (price(2) /= 3.0) error stop 6
print *, "ok"
contains
real function declared_again(n)
implicit none
integer, intent(in) :: n
procedure(real) :: price
declared_again = price(n) + 1.0
end function
end program

real function price(n)
implicit none
integer, intent(in) :: n
price = 1.5*n
end function

integer function weight(n)
implicit none
integer, intent(in) :: n
weight = 100 + n
end function
