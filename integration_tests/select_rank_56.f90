! A nested SELECT RANK on the RANK DEFAULT associate name of an assumed-size
! selector selects RANK (*) (the associate name is assumed-rank with the
! same attributes as the selector, F2023 11.1.10.3). Allocatable and pointer
! selectors, which are never assumed-size, keep selecting RANK (n).
module select_rank_56_m
implicit none
contains
  integer function nested(x) result(k)
    integer, intent(in) :: x(..)
    k = -100
    select rank (y => x)
    rank (0)
      k = 0
    rank default
      select rank (y)
      rank (*)
        k = -1
        if (y(1) /= 1 .or. y(6) /= 6) error stop "wrong elements in RANK (*)"
      rank (1)
        k = 1
      rank (2)
        k = 2
      rank default
        k = 100
      end select
    end select
  end function

  integer function nested_alloc(x) result(k)
    integer, allocatable, intent(in) :: x(..)
    k = -100
    select rank (y => x)
    rank (0)
      k = 0
    rank default
      select rank (y)
      rank (1)
        k = 1
      rank (2)
        k = 2
      rank default
        k = 100
      end select
    end select
  end function

  integer function nested_ptr(x) result(k)
    integer, pointer, intent(in) :: x(..)
    k = -100
    select rank (y => x)
    rank (0)
      k = 0
    rank default
      select rank (y)
      rank (1)
        k = 1
      rank (2)
        k = 2
      rank default
        k = 100
      end select
    end select
  end function
end module

program select_rank_56
use select_rank_56_m
implicit none
integer, target :: a(6) = [1, 2, 3, 4, 5, 6]
integer, target :: b(2, 3)
integer, allocatable :: c(:, :)
integer, pointer :: p(:, :)
b = reshape(a, [2, 3])
if (rank1(a) /= -1) error stop "x(*) actual: nested RANK (*) not selected"
if (rank2(a) /= -1) error stop "x(2,*) actual: nested RANK (*) not selected"
if (nested(a) /= 1) error stop "rank-1 actual: nested RANK (1) not selected"
if (nested(b) /= 2) error stop "rank-2 actual: nested RANK (2) not selected"
allocate(c(2, 3))
if (nested_alloc(c) /= 2) error stop "allocatable: nested RANK (2) not selected"
p => b
if (nested_ptr(p) /= 2) error stop "pointer: nested RANK (2) not selected"
p => b(:, 2:1)
if (nested_ptr(p) /= 2) error stop "empty pointer: nested RANK (2) not selected"
print *, "ok"
contains
  integer function rank1(x)
    integer, intent(in) :: x(*)
    rank1 = nested(x)
  end function
  integer function rank2(x)
    integer, intent(in) :: x(2, *)
    rank2 = nested(x)
  end function
end program
