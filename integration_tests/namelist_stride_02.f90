module namelist_stride_02_mod
implicit none
type :: item
    integer :: x = 0
    real(8) :: r = 0
    character(3) :: c = '---'
    integer :: y(3) = 0
end type
contains

    subroutine assumed(a, w)
        integer, intent(inout) :: a(5:), w(:,:)
        character(200) :: lines(6)
        namelist /ga/ a, w
        write(lines, nml=ga)
        a = 0
        w = 0
        read(lines, nml=ga)
    end subroutine

end module

program namelist_stride_02
! Namelist WRITE of arrays that are not contiguous, and READ of its output (#16704).
! GFortran writes consecutive elements.
use namelist_stride_02_mod
implicit none
integer, target :: t(12), u(4,3)
real(8), target :: d(6)
character(3), target :: c(6)
type(item), target :: q(5)
integer, pointer :: p(:), pr(:), p2(:,:), px(:), py(:)
real(8), pointer :: pd(:)
character(3), pointer :: pc(:)
type(item), pointer :: pq(:)
character(200) :: lines(60)
integer :: i
namelist /g/ p, pr, p2, px, py, pd, pc, pq

call set()
p => t(1:7:3)
pr => t(12:8:-2)
p2 => u(4:1:-2, 1:3:2)
px => q(1:2)%x
py => q(1)%y(3:1:-2)
pd => d(2:6:2)
pc => c(6:1:-2)
pq => q(5:3:-2)

! WRITE, then READ into cleared variables gives the same values
write(lines, nml=g)
if (index(lines(2), "P=1,4,7") == 0) error stop 13
if (index(lines(3), "PR=12,10,8") == 0) error stop 14
if (index(lines(4), "P2=4,2,12,10") == 0) error stop 15
t = 0; u = 0; d = 0; c = ' '
do i = 1, 5
    q(i) = item(0, 0.0d0, ' ', 0)
end do
read(lines, nml=g)
if (any(t /= [1, 0, 0, 4, 0, 0, 7, 8, 0, 10, 0, 12])) error stop 1
if (any(u /= reshape([0, 2, 0, 4, 0, 0, 0, 0, 0, 10, 0, 12], [4, 3]))) error stop 2
if (any(d /= [0, 2, 0, 4, 0, 6])) error stop 3
if (any(c /= ['   ', 'b  ', '   ', 'd  ', '   ', 'f  '])) error stop 4
if (any(q%x /= [1, 2, 3, 0, 5])) error stop 5
if (any(q(1)%y /= [10, 0, 12])) error stop 6
if (any(q(3)%y /= [30, 31, 32]) .or. any(q(5)%y /= [50, 51, 52])) error stop 7
if (any(q(2)%y /= 0) .or. any(q(4)%y /= 0)) error stop 8
if (any(q%c /= ['   ', '   ', 'q3 ', '   ', 'q5 '])) error stop 9
if (any(q%r /= [0, 0, 3, 0, 5])) error stop 10

! A component of the elements of an array
lines(1) = "&g px(2)=77 /"
read(lines(1), nml=g)
if (any(q%x /= [1, 77, 3, 0, 5])) error stop 16

! Assumed-shape dummies with a lower bound
call set()
call assumed(t(2:12:5), u(1:4:3, 3:1:-2))
if (any(t /= [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12])) error stop 11
if (any(u /= reshape([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12], [4, 3]))) error stop 12

contains

    subroutine set()
        integer :: j
        t = [(j, j = 1, 12)]
        u = reshape([(j, j = 1, 12)], [4, 3])
        d = [(real(j, 8), j = 1, 6)]
        do j = 1, 6
            c(j) = achar(iachar('a') + j - 1)
        end do
        do j = 1, 5
            q(j) = item(j, real(j, 8), 'q'//achar(iachar('0') + j), [10*j, 10*j + 1, 10*j + 2])
        end do
    end subroutine

end program
