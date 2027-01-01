program forall_construct_02
! The bounds of a FORALL construct are evaluated once, before its statements.
implicit none
type :: cell
    integer :: v
    integer :: w(2)
end type
type(cell) :: c(5)
integer :: i, j, k, n, lim(3), hits(6), grid(4, 4)
integer, pointer :: last
integer, target :: work(5)

! an element that the first statement changes
lim = [3, 2, 7]
hits = 0
forall (i = 1:lim(1))
    lim(i) = 1
    hits(i) = 100 + i
end forall
if (any(lim /= 1)) error stop 1
if (any(hits /= [101, 102, 103, 0, 0, 0])) error stop 1

! a variable that is assigned for the only active index value
n = 5
hits = 0
forall (i = 1:n, i == 4)
    n = 2
    hits(i) = 7
end forall
if (n /= 2 .or. any(hits /= [0, 0, 0, 7, 0, 0])) error stop 10
n = 5
k = 2
hits = 0
forall (i = n:n:k)
    n = 2
    k = 1
    hits(i) = 8
end forall
if (n /= 2 .or. k /= 1 .or. any(hits /= [0, 0, 0, 0, 8, 0])) error stop 11

! a bound that is read through a pointer
work = [4, 3, 2, 1, 5]
last => work(1)
hits = 0
forall (i = 1:last, work(i) > 1)
    work(i) = 1
    hits(i) = last
end forall
if (any(work /= [1, 1, 1, 1, 5])) error stop 2
if (any(hits /= [1, 1, 1, 0, 0, 0])) error stop 3

! bounds with a function, and a mask that uses both indices
grid = 0
forall (i = 1:upper(4), j = upper(1):4, i + j == 5)
    grid(i, j) = i
    grid(j, i) = grid(i, j) + 10
end forall
if (grid(1, 4) /= 14 .or. grid(2, 3) /= 13) error stop 4
if (grid(3, 2) /= 12 .or. grid(4, 1) /= 11) error stop 5
if (sum(grid) /= 50) error stop 6

! array components, reading the part that another index value assigns
do i = 1, 5
    c(i)%v = i
    c(i)%w = [i, -i]
end do
forall (i = 1:4)
    c(i)%v = c(i + 1)%v
    c(i + 1)%w = c(i)%w + c(i + 1)%v
end forall
if (any(c%v /= [2, 3, 4, 5, 5])) error stop 7
if (any([(c(i)%w(1), i = 1, 5)] /= [1, 4, 6, 8, 9])) error stop 8
if (any([(c(i)%w(2), i = 1, 5)] /= [-1, 2, 2, 2, 1])) error stop 9
print *, "ok"

contains

    pure integer function upper(n)
    integer, intent(in) :: n
    upper = n
    end function

end program
