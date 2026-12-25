module forall_index_01_mod
implicit none
integer :: i = 99, n = 4
integer(8) :: long = 77
contains

pure integer function twice(k)
integer, intent(in) :: k
twice = 2*k
end function

pure integer function host_index()
! the module variable, not the index
host_index = i
end function

subroutine statements(a, b)
integer, intent(inout) :: a(:), b(:)
forall (i = 1:n) a(i) = a(i + n)
forall (i = 1:n, a(i) > 5) b(i) = twice(i) + host_index()
end subroutine

subroutine constructs(a, b)
integer, intent(inout) :: a(:), b(:)
forall (i = 1:n, a(i) > 2)
    a(i) = a(i + n)
    b(i) = i
end forall
forall (long = 1:4)
    b(long + 4) = b(5 - long)
    a(long) = int(long)
end forall
end subroutine

subroutine nested(c)
integer, intent(inout) :: c(:, :)
integer :: j
j = 55
forall (i = 1:4)
    ! j <= i is in the mask rather than in the bound: when the inner bound
    ! depends on the outer index, GFortran 15 sizes the temporary of the
    ! inner mask with the outer index before setting it
    forall (j = 1:4, j <= i .and. mod(i + j, 2) == 0) c(i, j) = c(j, i) + 100
end forall
if (j /= 55) error stop 1
end subroutine
end module

program forall_index_01
! The index of a FORALL has the scope of the statement or construct
use forall_index_01_mod
implicit none
integer :: a(8), b(8), c(4, 4), k, t

a = [1, 2, 3, 4, 5, 6, 7, 8]
b = 0
call statements(a, b)
if (any(a /= [5, 6, 7, 8, 5, 6, 7, 8])) error stop 2
if (any(b /= [0, 103, 105, 107, 0, 0, 0, 0])) error stop 3
if (i /= 99) error stop 4

a = [1, 2, 3, 4, 5, 6, 7, 8]
b = 0
call constructs(a, b)
if (any(a /= [1, 2, 3, 4, 5, 6, 7, 8])) error stop 5
if (any(b /= [0, 0, 3, 4, 4, 3, 0, 0])) error stop 6
if (i /= 99 .or. long /= 77) error stop 7

c = reshape([(k, k = 1, 16)], [4, 4])
call nested(c)
if (any(c(:, 1) /= [101, 2, 109, 4])) error stop 8
if (any(c(:, 2) /= [5, 106, 7, 114])) error stop 9
if (i /= 99) error stop 10

! a local variable, also from an internal procedure, ASSOCIATE and BLOCK
k = 33
forall (k = 1:8) a(k) = 9 - k
if (k /= 33) error stop 11
forall (k = 1:7) a(k) = a(k + 1)
if (k /= 33 .or. any(a /= [7, 6, 5, 4, 3, 2, 1, 1])) error stop 12
call internal()
if (k /= 33 .or. any(a /= [6, 5, 4, 3, 2, 1, 1, 1])) error stop 13
associate (d => a(1:8))
    forall (k = 1:7) d(k) = d(k + 1)
end associate
block
    integer :: e(8)
    e = a
    forall (k = 1:7)
        e(k) = e(k + 1)
        a(k) = e(k)
    end forall
end block
if (k /= 33 .or. any(a /= [4, 3, 2, 1, 1, 1, 1, 1])) error stop 14

! threads do not share the index
c = 0
!$omp parallel do
do t = 1, 4
    forall (k = 1:4)
        c(k, t) = k + t
        c(k, t) = c(5 - k, t) + 10*c(k, t)
    end forall
end do
!$omp end parallel do
do t = 1, 4
    do k = 1, 4
        if (c(k, t) /= 5 - k + t + 10*(k + t)) error stop 15
    end do
end do
print *, "ok"

contains

subroutine internal()
forall (k = 1:7) a(k) = a(k + 1)
end subroutine
end program
