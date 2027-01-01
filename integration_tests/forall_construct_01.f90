program forall_construct_01
! The statements of a FORALL construct are executed one after another, each
! for all index values, and the mask is evaluated once.
implicit none
type :: cell
    integer :: v
    integer :: w
end type
integer :: i, j, n, step
integer :: p(7), q(7), m(3, 4), t(3, 4), k(4)
type(cell) :: c(5)
logical :: on(6)

! reverse two arrays in place
n = 6
p = [(i, i = 1, 7)]
q = 10*p
forall (i = 1:n)
    p(i) = p(n + 1 - i)
    q(i) = q(n + 1 - i) + p(i)
end forall
if (any(p /= [6, 5, 4, 3, 2, 1, 7])) error stop 1
if (any(q /= [66, 55, 44, 33, 22, 11, 70])) error stop 2

! a statement reads what the previous one assigned for another index value
p = [3, 1, 4, 1, 5, 9, 2]
q = 0
forall (i = 2:7)
    p(i) = p(i - 1)
    q(i - 1) = p(i)
end forall
if (any(p /= [3, 3, 1, 4, 1, 5, 9])) error stop 3
if (any(q /= [3, 1, 4, 1, 5, 9, 0])) error stop 4

! the first statement changes what the mask reads
p = [2, -1, 5, -3, 0, 8, -6]
q = 0
forall (i = 1:7, p(i) > 0)
    p(i) = -p(i)
    q(i) = q(i) + 1
end forall
if (any(p /= [-2, -1, -5, -3, 0, -8, -6])) error stop 5
if (any(q /= [1, 0, 1, 0, 0, 1, 0])) error stop 6

! two indices, strides, a negative step and a mask
m = reshape([(i, i = 1, 12)], [3, 4])
t = 0
step = -2
forall (i = 3:1:step, j = 1:4, mod(m(i, j), 3) /= 0)
    m(i, j) = m(i, 5 - j)
    t(i, 5 - j) = m(i, j)
end forall
if (any(m /= reshape([10, 2, 3, 7, 5, 6, 4, 8, 9, 1, 11, 12], [3, 4]))) error stop 7
if (any(t /= reshape([1, 0, 0, 4, 0, 0, 7, 0, 0, 10, 0, 0], [3, 4]))) error stop 8

! a nested construct whose bounds use the outer index
m = 1
t = 0
forall (i = 1:3)
    m(i, 1) = i
    forall (j = 2:i + 1)
        m(i, j) = m(i, j - 1) + 10*j
        t(i, j) = m(4 - i, 1)
    end forall
end forall
if (any(m /= reshape([1, 2, 3, 21, 22, 23, 1, 31, 31, 1, 1, 41], [3, 4]))) error stop 9
if (any(t /= reshape([0, 0, 0, 3, 2, 1, 0, 2, 1, 0, 0, 1], [3, 4]))) error stop 10

! components, and no index values at all
do i = 1, 5
    c(i)%v = i
    c(i)%w = -i
end do
forall (i = 1:4)
    c(i)%v = c(i + 1)%v
    c(i + 1)%w = c(i)%w + c(i + 1)%v
end forall
if (any(c%v /= [2, 3, 4, 5, 5])) error stop 11
if (any(c%w /= [-1, 2, 2, 2, 1])) error stop 12
on = .true.
k = 5
forall (i = 4:1, on(i))
    k(i) = 0
    on(i) = .false.
end forall
if (any(k /= 5) .or. .not. all(on)) error stop 13

! WHERE inside a FORALL construct
m = reshape([(i, i = 1, 12)], [3, 4])
t = 0
forall (i = 1:3)
    where (m(i, :) > 5)
        m(i, :) = 0
    elsewhere
        m(i, :) = m(i, :) + 100
    end where
    t(i, :) = m(4 - i, :)
end forall
if (any(m /= reshape([101, 102, 103, 104, 105, 0, 0, 0, 0, 0, 0, 0], [3, 4]))) error stop 14
if (any(t /= reshape([103, 102, 101, 0, 105, 104, 0, 0, 0, 0, 0, 0], [3, 4]))) error stop 15

! statements with labels
k = [4, 3, 2, 1]
p = 0
forall (i = 1:4)
10  k(i) = i*i
20  p(i) = k(5 - i)
end forall
if (any(k /= [1, 4, 9, 16])) error stop 16
if (any(p /= [16, 9, 4, 1, 0, 0, 0])) error stop 17
print *, "ok"
end program
