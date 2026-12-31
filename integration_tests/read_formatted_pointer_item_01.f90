module read_formatted_pointer_item_01_mod
implicit none
type :: t
    integer, allocatable :: ia
    integer, pointer :: ip => null()
    real(8), allocatable :: ra
    real(8), pointer :: rp => null()
    complex, allocatable :: za
    complex, pointer :: zp => null()
    logical, allocatable :: la
    logical, pointer :: lp => null()
end type
contains

subroutine create(v)
    type(t), intent(inout) :: v
    allocate(v%ia, v%ip, v%ra, v%rp, v%za, v%zp, v%la, v%lp)
    v%ia = -1; v%ip = -1; v%ra = -1; v%rp = -1; v%za = -1; v%zp = -1
    v%la = .false.; v%lp = .false.
end subroutine

subroutine check(v, code)
    type(t), intent(in) :: v
    integer, intent(in) :: code
    if (v%ia /= 1 .or. v%ip /= 2) error stop code
    if (v%ra /= 3 .or. v%rp /= 4) error stop code + 1
    if (v%za /= (5, 6) .or. v%zp /= (7, 8)) error stop code + 2
    if (.not. v%la .or. .not. v%lp) error stop code + 3
end subroutine

subroutine destroy(v)
    type(t), intent(inout) :: v
    deallocate(v%ia, v%ip, v%ra, v%rp, v%za, v%zp, v%la, v%lp)
end subroutine
end module

program read_formatted_pointer_item_01
! Scalars that are allocatable or pointers, and such components, as items of a
! formatted READ: given at once, in an implied DO, and next to an item that
! depends on an earlier one (#15698).
use read_formatted_pointer_item_01_mod
implicit none
character(20) :: items = " 1 2 3 4 5 6 7 8 T T"
character(*), parameter :: fmt = '(2i2,6f2.0,2l2)', fmt_n = '(i1,3i2,6f2.0,2l2)'
integer, allocatable :: ia
integer, pointer :: ip
real(8), allocatable :: ra
real(8), pointer :: rp
complex, allocatable :: za
complex, pointer :: zp
logical, allocatable :: la
logical, pointer :: lp
type(t) :: v, w(2)
integer :: i, n, a(2)
character(23) :: s
character(40) :: s2

allocate(ia, ip, ra, rp, za, zp, la, lp)

call reset()
read(items, fmt) ia, ip, ra, rp, za, zp, la, lp
call check_variables(1)

call reset()
read(items, fmt) (ia, ip, ra, rp, za, zp, la, lp, i=1,1)
call check_variables(5)

call create(v)
read(items, fmt) v%ia, v%ip, v%ra, v%rp, v%za, v%zp, v%la, v%lp
call check(v, 9)
call destroy(v)

call create(w(1))
call create(w(2))
s2 = items // items
read(s2, fmt="(2(2i2,6f2.0,2l2))") (w(i)%ia, w(i)%ip, w(i)%ra, w(i)%rp, w(i)%za, w(i)%zp, &
    w(i)%la, w(i)%lp, i=1,2)
call check(w(1), 13)
call check(w(2), 17)
call destroy(w(1))
call destroy(w(2))

! The subscript of the second item is the first item
s = "2 9" // items
call reset()
n = 1
a = -1
read(s, fmt_n) n, a(n), ia, ip, ra, rp, za, zp, la, lp
if (n /= 2 .or. any(a /= [-1, 9])) error stop 21
call check_variables(22)

call reset()
n = 1
a = -1
read(s, fmt_n) n, a(n), (ia, ip, ra, rp, za, zp, la, lp, i=1,1)
if (n /= 2 .or. any(a /= [-1, 9])) error stop 26
call check_variables(27)

call create(v)
n = 1
a = -1
read(s, fmt_n) n, a(n), v%ia, v%ip, v%ra, v%rp, v%za, v%zp, v%la, v%lp
if (n /= 2 .or. any(a /= [-1, 9])) error stop 31
call check(v, 32)
call destroy(v)

! The bound of the loop and the selected element are earlier items
call create(w(1))
call create(w(2))
n = 1
a = -1
read(s, fmt_n) n, a(n), (w(i)%ia, w(i)%ip, w(i)%ra, w(i)%rp, w(i)%za, w(i)%zp, &
    w(i)%la, w(i)%lp, i=n,2)
if (n /= 2 .or. any(a /= [-1, 9])) error stop 36
if (w(1)%ia /= -1 .or. w(1)%ip /= -1) error stop 37
call check(w(2), 38)
call destroy(w(1))
call destroy(w(2))

deallocate(ia, ip, ra, rp, za, zp, la, lp)
print *, "ok"

contains

subroutine reset()
    ia = -1; ip = -1; ra = -1; rp = -1; za = -1; zp = -1
    la = .false.; lp = .false.
end subroutine

subroutine check_variables(code)
    integer, intent(in) :: code
    if (ia /= 1 .or. ip /= 2) error stop code
    if (ra /= 3 .or. rp /= 4) error stop code + 1
    if (za /= (5, 6) .or. zp /= (7, 8)) error stop code + 2
    if (.not. la .or. .not. lp) error stop code + 3
end subroutine
end program
