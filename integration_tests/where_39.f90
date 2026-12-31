! A section read in place by the value of a WHERE assignment to the same
! section, and read after an earlier statement of the construct assigned it
program where_39
implicit none
type :: tt
    integer :: v(4)
end type
type(tt), target :: ts
type(tt) :: b
integer :: x(6), r(4), y(3,3), i, n
integer, target :: t(6)
integer, pointer :: p(:)
logical :: m(4)

n = 4
m = [.true., .false., .true., .true.]

! The value reads the same section
x = [(i, i = 1, 6)]
where (m) x(1:n) = x(1:n)*2 + 1
if (any(x /= [3, 2, 7, 9, 5, 6])) error stop 1

! The mask reads the section too
x = [(i, i = 1, 6)]
where (x(1:n) > 2)
    x(1:n) = x(1:n) - 3
elsewhere
    x(1:n) = -x(1:n)
end where
if (any(x /= [-1, -2, 0, 1, 5, 6])) error stop 2

! An overlapping section and a reversed one are not the same section
x = [(i, i = 1, 6)]
where (m) x(2:n+1) = x(1:n) + x(2:n+1)
if (any(x /= [1, 3, 3, 7, 9, 6])) error stop 3
x = [(i, i = 1, 6)]
where (m) x(1:n) = x(1:n) + 10*x(n:1:-1)
if (any(x /= [41, 2, 23, 14, 5, 6])) error stop 4

! A section of rank 2
y = reshape([(i, i = 1, 9)], [3, 3])
where (y(:,1:2) > 2)
    y(:,1:2) = y(:,1:2) + 10
elsewhere
    y(:,1:2) = -y(:,1:2)
end where
if (any(y /= reshape([-1, -2, 13, 14, 15, 16, 7, 8, 9], [3, 3]))) error stop 5

! A section of a component
b%v = [(i, i = 1, 4)]
where (m(1:3)) b%v(2:n) = b%v(2:n)*3
if (any(b%v /= [1, 6, 3, 12])) error stop 6

! A section of a TARGET that the value also reads through a pointer
t = [(i, i = 1, 6)]
p => t(n:1:-1)
where (m) t(1:n) = t(1:n) + 10*p
if (any(t /= [41, 2, 23, 14, 5, 6])) error stop 7

! Later statements read the section after an earlier one assigned it
x = [(i, i = 1, 6)]
r = 0
where (m)
    x(1:n) = x(1:n) + 7
    r = x(1:n) + 2
    x(1:n) = x(1:n)*r
end where
if (any(x /= [80, 2, 120, 143, 5, 6])) error stop 8
if (any(r /= [10, 0, 12, 13])) error stop 9

! A nested mask reads what an earlier statement assigned
x = [(i, i = 1, 6)]
r = 0
where (m)
    x(1:n) = x(1:n) + 7
    where (x(1:n) > 8) r = 1
end where
if (any(x /= [8, 2, 10, 11, 5, 6])) error stop 10
if (any(r /= [0, 0, 1, 1])) error stop 11
ts%v = [(i, i = 1, 4)]
r = 0
where (m)
    ts%v = ts%v + 7
    where (ts%v > 8) r = 1
end where
if (any(ts%v /= [8, 2, 10, 11])) error stop 12
if (any(r /= [0, 0, 1, 1])) error stop 13

! The mask reads elements that a statement assigns
x = 1
r = 0
where (x(1:n) > 0)
    r = 1
    x(2:n+1) = x(2:n+1) - r
end where
if (any(x /= [1, 0, 0, 0, 0, 1])) error stop 14
if (any(r /= 1)) error stop 15
x = 1
where (x(1:n) > 0) x(2:n+1) = minus_one(x(2:n+1))
if (any(x /= [1, 0, 0, 0, 0, 1])) error stop 16

print *, "ok"
contains
    elemental integer function minus_one(i)
        integer, intent(in) :: i
        minus_one = i - 1
    end function
end program
