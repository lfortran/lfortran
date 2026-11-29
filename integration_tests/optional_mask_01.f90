! An optional dummy that is not present, passed as MASK= to an array
! intrinsic, makes the intrinsic act as if MASK were absent (F2018 15.5.2.13)
module optional_mask_01_m
implicit none
contains
integer function top(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  integer :: k(1)
  k = maxloc(xs, mask=keep)
  top = k(1)
end function
integer function bot(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  integer :: k(1)
  k = minloc(xs, mask=keep)
  bot = k(1)
end function
integer function top_dim(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  top_dim = maxloc(xs, dim=1, mask=keep)
end function
real function total(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  total = sum(xs, mask=keep)
end function
real function total_pos(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  total_pos = sum(xs, keep)
end function
real function big(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  big = maxval(xs, mask=keep)
end function
real function small(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  small = minval(xs, mask=keep)
end function
real function prod(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  prod = product(xs, mask=keep)
end function
integer function ior_all(xs, keep)
  integer, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  ior_all = iany(xs, mask=keep)
end function
subroutine col_sums(a, keep, r)
  real, intent(in) :: a(:,:)
  logical, intent(in), optional :: keep(:,:)
  real, intent(out) :: r(:)
  r = sum(a, dim=1, mask=keep)
end subroutine
subroutine col_sums_pos(a, keep, r)
  real, intent(in) :: a(:,:)
  logical, intent(in), optional :: keep(:,:)
  real, intent(out) :: r(:)
  r = sum(a, 1, keep)
end subroutine
subroutine loc2(a, keep, r)
  real, intent(in) :: a(:,:)
  logical, intent(in), optional :: keep(:,:)
  integer, intent(out) :: r(2)
  r = maxloc(a, mask=keep)
end subroutine
real function scal(xs, flag)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: flag
  scal = sum(xs, mask=flag)
end function
real function host(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  host = inner()
contains
  real function inner()
    inner = sum(xs, mask=keep)
  end function
end function
integer function count_loop(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  real :: y(size(xs))
  y = xs
  count_loop = 0
  do while (sum(y, mask=keep) > 1.0)
    y = y / 2
    count_loop = count_loop + 1
  end do
end function
logical function in_if(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  if (sum(xs, mask=keep) > 10.0) then
    in_if = .true.
  else if (maxval(xs, mask=keep) > 4.0) then
    in_if = .false.
  else
    in_if = .false.
  end if
end function
subroutine print_it(xs, keep)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: keep(:)
  print *, sum(xs, mask=keep), maxloc(xs, mask=keep)
end subroutine
real function both(xs, k1, k2)
  real, intent(in) :: xs(:)
  logical, intent(in), optional :: k1(:), k2(:)
  both = sum(xs, mask=k1) + 10 * sum(xs, mask=k2)
end function
end module

program optional_mask_01
use optional_mask_01_m
implicit none
real :: v(4), a(2,3), r(3)
integer :: iv(3), l(2)
logical :: m(4), ma(2,3)
v = [3.0, 9.0, 1.0, 5.0]
m = [.true., .false., .true., .true.]
iv = [1, 2, 4]
a = reshape([1., 2., 3., 4., 5., 6.], [2, 3])
ma = reshape([.true., .false., .true., .false., .false., .true.], [2, 3])
if (top(v) /= 2) error stop 1
if (top(v, m) /= 4) error stop 2
if (bot(v) /= 3) error stop 3
if (bot(v, [.true., .true., .false., .true.]) /= 1) error stop 4
if (top_dim(v) /= 2) error stop 5
if (top_dim(v, m) /= 4) error stop 6
if (total(v) /= 18.0) error stop 7
if (total(v, m) /= 9.0) error stop 8
if (total_pos(v) /= 18.0) error stop 9
if (total_pos(v, m) /= 9.0) error stop 10
if (big(v) /= 9.0) error stop 11
if (big(v, m) /= 5.0) error stop 12
if (small(v) /= 1.0) error stop 13
if (small(v, [.true., .true., .false., .true.]) /= 3.0) error stop 14
if (prod(v) /= 135.0) error stop 15
if (prod(v, m) /= 15.0) error stop 16
if (ior_all(iv) /= 7) error stop 19
if (ior_all(iv, [.true., .false., .true.]) /= 5) error stop 20
call col_sums(a, r=r)
if (any(r /= [3., 7., 11.])) error stop 21
call col_sums(a, ma, r)
if (any(r /= [1., 3., 6.])) error stop 22
call col_sums_pos(a, r=r)
if (any(r /= [3., 7., 11.])) error stop 23
call col_sums_pos(a, ma, r)
if (any(r /= [1., 3., 6.])) error stop 24
call loc2(a, r=l)
if (any(l /= [2, 3])) error stop 25
call loc2(a, ma, l)
if (any(l /= [2, 3])) error stop 26
call loc2(a, reshape([.true., .true., .true., .false., .false., .false.], [2, 3]), l)
if (any(l /= [1, 2])) error stop 27
if (scal(v) /= 18.0) error stop 28
if (scal(v, .false.) /= 0.0) error stop 29
if (host(v) /= 18.0) error stop 30
if (host(v, m) /= 9.0) error stop 31
if (count_loop(v) /= 5) error stop 32
if (count_loop(v, m) /= 4) error stop 33
if (.not. in_if(v)) error stop 34
if (in_if(v, m)) error stop 35
call print_it(v)
call print_it(v, m)
if (both(v) /= 198.0) error stop 36
if (both(v, k2=m) /= 108.0) error stop 37
if (both(v, m) /= 189.0) error stop 38
print *, "OK"
end program optional_mask_01
