! A component of an element of an assumed-rank dummy of derived type,
! polymorphic or not, inside SELECT RANK
module select_rank_component_02_mod
implicit none
type :: t
    integer :: n = 3
end type
contains
integer function rank_sum(x)
    class(t), intent(in) :: x(..)
    select rank (x)
    rank (1)
        rank_sum = 1*1000 + size(x) + 100*x(1)%n + 10*x(size(x))%n
    rank (2)
        rank_sum = 2*1000 + size(x) + 100*x(1, 2)%n + 10*x(2, 1)%n
    rank default
        rank_sum = -1
    end select
end function

integer function rank_sum_type(x)
    type(t), intent(in) :: x(..)
    select rank (x)
    rank (1)
        rank_sum_type = sum(x(2:3)%n) + 100*x(1)%n
    rank (2)
        rank_sum_type = 100*x(2, 2)%n
    rank default
        rank_sum_type = -1
    end select
end function
end module

program select_rank_component_02
use select_rank_component_02_mod
implicit none
type(t) :: arr(3), arr2(2, 2)
arr(3)%n = 4
arr2%n = 5
arr2(2, 1)%n = 6
if (rank_sum(arr) /= 1343) error stop 1
if (rank_sum(arr2) /= 2564) error stop 2
if (rank_sum_type(arr) /= 307) error stop 3
if (rank_sum_type(arr2) /= 500) error stop 4
print *, "ok"
end program
