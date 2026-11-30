! An implied-shape named constant of derived type keeps its declared lower
! bounds, as one of intrinsic type does. A component taken across a rank-2
! constant, cg%k, is not a whole array, so its bounds start at 1.
program lbound_08
implicit none
type :: lbound_08_t
    integer :: k
end type
type(lbound_08_t), parameter :: tp(4:*) = [lbound_08_t(1), lbound_08_t(2)]
type(lbound_08_t), parameter :: ts(*, 0:*) = reshape([lbound_08_t(1), &
    lbound_08_t(2), lbound_08_t(3), lbound_08_t(4)], [2, 2])
type(lbound_08_t), parameter :: cg(-1:0, 2:3) = reshape([lbound_08_t(1), &
    lbound_08_t(3), lbound_08_t(5), lbound_08_t(7)], [2, 2])
if (any(lbound(tp) /= [4])) error stop
if (any(ubound(tp) /= [5])) error stop
if (tp(5)%k /= 2) error stop
if (any(lbound(ts) /= [1, 0])) error stop
if (any(ubound(ts) /= [2, 1])) error stop
if (ts(2, 1)%k /= 4) error stop
if (any(lbound(cg%k) /= [1, 1]) .or. any(ubound(cg%k) /= [2, 2])) error stop
print *, "ok"
end program
