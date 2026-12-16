! Allocatable and pointer array components passed to assumed-rank
! (also allocatable and pointer), assumed-shape and type(*) assumed-rank
! dummies of bind(c) procedures (#17154)
module bindc_assumed_rank_component_01_m
use iso_c_binding, only: c_float, c_int
implicit none

type :: node_t
    real(c_float), allocatable :: buf(:)
    real(c_float), pointer :: pbuf(:) => null()
    real(c_float), allocatable :: mat(:,:)
end type

type :: outer_t
    type(node_t) :: in
end type

contains

subroutine take(buf, r, n, s) bind(c)
    real(c_float), intent(inout) :: buf(..)
    integer(c_int), intent(out) :: r, n
    real(c_float), intent(out) :: s
    r = rank(buf)
    n = int(size(buf), c_int)
    select rank (buf)
    rank (1)
        s = sum(buf)
        buf(1) = buf(1) + 100.0
    rank (2)
        s = sum(buf)
        buf(1, 1) = buf(1, 1) + 100.0
    rank default
        s = -1.0
    end select
end subroutine

subroutine take_shape(buf, n, s) bind(c)
    real(c_float), intent(in) :: buf(:)
    integer(c_int), intent(out) :: n
    real(c_float), intent(out) :: s
    n = int(size(buf), c_int)
    s = sum(buf)
end subroutine

subroutine take_any(buf, r, n) bind(c)
    type(*), intent(in) :: buf(..)
    integer(c_int), intent(out) :: r, n
    r = rank(buf)
    n = int(size(buf), c_int)
end subroutine

subroutine grow(buf, n) bind(c)
    real(c_float), allocatable, intent(inout) :: buf(..)
    integer(c_int), value :: n
    select rank (buf)
    rank (1)
        if (allocated(buf)) deallocate(buf)
        allocate(buf(n))
        buf = 7.0
    rank default
        error stop 40
    end select
end subroutine

subroutine point(buf, n) bind(c)
    real(c_float), pointer, intent(inout) :: buf(..)
    integer(c_int), value :: n
    select rank (buf)
    rank (1)
        allocate(buf(n))
        buf = 3.0
    rank default
        error stop 41
    end select
end subroutine

end module

program bindc_assumed_rank_component_01
use bindc_assumed_rank_component_01_m
implicit none
type(node_t) :: node
type(node_t), pointer :: pnode
type(node_t) :: xs(2)
type(outer_t) :: o
type(node_t) :: fresh
real(c_float), target :: tgt(4)
integer(c_int) :: r, n
real(c_float) :: s

allocate(node%buf(5))
node%buf = [1.0, 2.0, 3.0, 4.0, 5.0]
call take(node%buf, r, n, s)
print *, r, n, s
if (r /= 1 .or. n /= 5) error stop 1
if (abs(s - 15.0) > 1e-5) error stop 2
if (abs(node%buf(1) - 101.0) > 1e-5) error stop 3

tgt = [1.0, 2.0, 3.0, 4.0]
node%pbuf => tgt
call take(node%pbuf, r, n, s)
if (r /= 1 .or. n /= 4) error stop 4
if (abs(s - 10.0) > 1e-5) error stop 5
if (abs(tgt(1) - 101.0) > 1e-5) error stop 6

allocate(pnode)
allocate(pnode%buf(3))
pnode%buf = [2.0, 4.0, 6.0]
call take(pnode%buf, r, n, s)
if (r /= 1 .or. n /= 3) error stop 7
if (abs(s - 12.0) > 1e-5) error stop 8

allocate(xs(2)%buf(2))
xs(2)%buf = [7.0, 8.0]
call take(xs(2)%buf, r, n, s)
if (r /= 1 .or. n /= 2) error stop 9
if (abs(s - 15.0) > 1e-5) error stop 10
if (abs(xs(2)%buf(1) - 107.0) > 1e-5) error stop 11

allocate(o%in%buf(4))
o%in%buf = [1.0, 1.0, 1.0, 1.0]
call take(o%in%buf, r, n, s)
if (r /= 1 .or. n /= 4) error stop 12
if (abs(s - 4.0) > 1e-5) error stop 13

allocate(node%mat(2, 3))
node%mat = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [2, 3])
call take(node%mat, r, n, s)
if (r /= 2 .or. n /= 6) error stop 14
if (abs(s - 21.0) > 1e-5) error stop 15
if (abs(node%mat(1, 1) - 101.0) > 1e-5) error stop 16

node%buf = [1.0, 2.0, 3.0, 4.0, 5.0]
call take_shape(node%buf, n, s)
if (n /= 5) error stop 17
if (abs(s - 15.0) > 1e-5) error stop 18

call take_shape(o%in%buf, n, s)
if (n /= 4) error stop 19
if (abs(s - 104.0) > 1e-5) error stop 20

call take_any(node%buf, r, n)
if (r /= 1 .or. n /= 5) error stop 21

call take_any(node%mat, r, n)
if (r /= 2 .or. n /= 6) error stop 22

call grow(fresh%buf, 3)
if (.not. allocated(fresh%buf)) error stop 23
if (size(fresh%buf) /= 3) error stop 24
if (any(fresh%buf /= 7.0)) error stop 25

call grow(node%buf, 6)
if (size(node%buf) /= 6) error stop 26
if (any(node%buf /= 7.0)) error stop 27

call grow(xs(1)%buf, 2)
if (size(xs(1)%buf) /= 2) error stop 28
if (any(xs(1)%buf /= 7.0)) error stop 29

call point(fresh%pbuf, 2)
if (.not. associated(fresh%pbuf)) error stop 30
if (size(fresh%pbuf) /= 2) error stop 31
if (any(fresh%pbuf /= 3.0)) error stop 32
deallocate(fresh%pbuf)

deallocate(pnode%buf)
deallocate(pnode)
print *, "ok"
end program
