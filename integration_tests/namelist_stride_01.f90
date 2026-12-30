module namelist_stride_01_mod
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
        character(80) :: line
        namelist /ga/ a, w
        line = "&ga a(6)=77 w(2,2)=88 /"
        read(line, nml=ga)
    end subroutine

end module

program namelist_stride_01
! Namelist READ into arrays that are not contiguous (#21560)
use namelist_stride_01_mod
implicit none
integer, target :: t(12), u(4,3)
real(8), target :: d(6)
character(3), target :: c(6)
type(item), target :: q(5)
integer, pointer :: p(:), pr(:), p2(:,:), py(:)
real(8), pointer :: pd(:)
character(3), pointer :: pc(:)
type(item), pointer :: pq(:)
character(200) :: lines(3)
integer :: i
namelist /g/ p, pr, p2, py, pd, pc, pq

call set()
p => t(1:7:3)
pr => t(12:8:-2)
p2 => u(4:1:-2, 1:3:2)
py => q(1)%y(3:1:-2)
pd => d(2:6:2)
pc => c(6:1:-2)
pq => q(5:3:-2)

! Elements and sections
call set()
lines(1) = "&g p(2)=70 pr(1)=71 pr(2:3)=72,73 p2(1,2)=74 p2(2,:)=75,76"
lines(2) = "py(1)=78 pd(3)=7.5 pc(1)='xyz' pq(2)%x=79 pq(2)%y(2)=81"
lines(3) = "p(3:1:-2)=82,83 /"
read(lines, nml=g)
if (any(t /= [83, 2, 3, 70, 5, 6, 82, 73, 9, 72, 11, 71])) error stop 11
if (any(u /= reshape([1, 75, 3, 4, 5, 6, 7, 8, 9, 76, 11, 74], [4, 3]))) error stop 12
if (any(q%x /= [1, 2, 79, 4, 5])) error stop 13
if (any(q(1)%y /= [10, 11, 78])) error stop 14
if (any(q(3)%y /= [30, 81, 32]) .or. any(q(5)%y /= [50, 51, 52])) error stop 15
if (any(d /= [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 7.5d0])) error stop 16
if (any(c /= ['a  ', 'b  ', 'c  ', 'd  ', 'e  ', 'xyz'])) error stop 17

! Assumed-shape dummies with a lower bound
call set()
call assumed(t(2:12:5), u(1:4:3, 3:1:-2))
if (any(t /= [1, 2, 3, 4, 5, 6, 77, 8, 9, 10, 11, 12])) error stop 18
if (any(u /= reshape([1, 2, 3, 88, 5, 6, 7, 8, 9, 10, 11, 12], [4, 3]))) error stop 19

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
