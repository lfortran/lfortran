! Forwarding the selector of a RANK (*) block (or its associate name) as a
! whole actual argument: the actual is a rank-one assumed-size array (F2023
! 11.1.10.3), so an assumed-rank dummy is assumed-size of rank one and
! selects RANK (*) (F2023 8.5.8.7), and explicit-shape and assumed-size
! dummies get the selector's elements by sequence association.
! Only `llvm`: GFortran 16 passes the selector of x(2,*) to an assumed-rank
! dummy as rank 2 (it selects RANK DEFAULT), and passes a wrong address to
! the explicit-shape dummy.
module select_rank_57_m
implicit none
contains
  integer function inner(x) result(k)
    integer, intent(in) :: x(..)
    k = -100
    select rank (x)
    rank (*)
      if (rank(x) /= 1) error stop "RANK (*): rank(x) /= 1"
      if (lbound(x, 1) /= 1) error stop "RANK (*): lbound(x, 1) /= 1"
      if (any(x(1:6) /= [1, 2, 3, 4, 5, 6])) error stop "RANK (*): wrong elements"
      k = -1
    rank (1)
      k = 1
    rank (2)
      k = 2
    end select
  end function

  integer function sum_expl(x, n) result(s)
    integer, intent(in) :: n
    integer, intent(in) :: x(n)
    s = sum(x)
  end function

  integer function sum_size(x, n) result(s)
    integer, intent(in) :: n
    integer, intent(in) :: x(*)
    s = sum(x(1:n))
  end function

  subroutine sub_inner(x, k)
    integer, intent(in) :: x(..)
    integer, intent(out) :: k
    k = inner(x)
  end subroutine

  integer function outer(x) result(k)
    integer, intent(in) :: x(..)
    k = -200
    select rank (x)
    rank (*)
      k = inner(x)
      if (sum_expl(x, 6) /= 21) error stop "outer: explicit-shape dummy"
      if (sum_size(x, 6) /= 21) error stop "outer: assumed-size dummy"
      if (sum_expl(x(2:3), 2) /= 5) error stop "outer: section"
    end select
  end function

  integer function outer_assoc(x) result(k)
    integer, intent(in) :: x(..)
    k = -200
    select rank (y => x)
    rank (*)
      call sub_inner(y, k)
      if (sum_expl(y, 6) /= 21) error stop "outer_assoc: explicit-shape dummy"
      if (sum_size(y, 6) /= 21) error stop "outer_assoc: assumed-size dummy"
    rank default
      k = -300
    end select
  end function
end module

program select_rank_57
use select_rank_57_m
implicit none
integer :: a(6) = [1, 2, 3, 4, 5, 6]
integer :: k
call rank1(a, k)
if (k /= -1) error stop "x(*) actual: RANK (*) not selected"
call rank2(a, k)
if (k /= -1) error stop "x(2,*) actual: RANK (*) not selected"
call rank1_assoc(a, k)
if (k /= -1) error stop "x(*) actual, associate name: RANK (*) not selected"
call rank2_assoc(a, k)
if (k /= -1) error stop "x(2,*) actual, associate name: RANK (*) not selected"
print *, "ok"
contains
  subroutine rank1(x, k)
    integer, intent(in) :: x(*)
    integer, intent(out) :: k
    k = outer(x)
  end subroutine
  subroutine rank2(x, k)
    integer, intent(in) :: x(2, *)
    integer, intent(out) :: k
    k = outer(x)
  end subroutine
  subroutine rank1_assoc(x, k)
    integer, intent(in) :: x(*)
    integer, intent(out) :: k
    k = outer_assoc(x)
  end subroutine
  subroutine rank2_assoc(x, k)
    integer, intent(in) :: x(2, *)
    integer, intent(out) :: k
    k = outer_assoc(x)
  end subroutine
end program
