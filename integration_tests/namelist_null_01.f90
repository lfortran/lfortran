program namelist_null_01
! Null values in namelist input leave the elements unchanged and are counted:
! `,,`, `r*` (#16994) and a separator directly after the `=` (#18215)
implicit none
type :: inner
    integer :: x = -1, y(3) = -2
end type
type :: outer
    real :: a = -3
    character(3) :: c = '---'
    logical :: l = .true.
end type
integer :: v(6), w(2,3), n, m, ios, i
integer(1) :: i1(4)
integer(8) :: i8(4)
real(4) :: r4(4)
real(8) :: r8(4)
complex :: z(4)
logical :: l(4)
character(3) :: c(4)
type(inner) :: s, q(3)
type(outer) :: o(2)
namelist /g/ v, w, n, m, i1, i8, r4, r8, z, l, c, s, q, o

! Two separators, whole array
call read_group("v=1,,3")
call check_v([1, -1, 3, -1, -1, -1], 1)
call read_group("v=1,,,4 n=5")
call check_v([1, -1, -1, 4, -1, -1], 2)
if (n /= 5) error stop 3
call read_group("v=1 , , 3, n=5, m=6")
call check_v([1, -1, 3, -1, -1, -1], 4)
if (n /= 5 .or. m /= 6) error stop 5

! Null values before the next name and before the end
call read_group("v=1,, n=5")
call check_v([1, -1, -1, -1, -1, -1], 6)
if (n /= 5) error stop 7
call read_group("v=1,,,,,, n=5")
call check_v([1, -1, -1, -1, -1, -1], 8)
if (n /= 5) error stop 9
call read_group("v=1,2,,")
call check_v([1, 2, -1, -1, -1, -1], 10)
call read_group("n=1,, m=6")
if (n /= 1 .or. m /= 6) error stop 11

! r*
call read_group("v=2*,7")
call check_v([-1, -1, 7, -1, -1, -1], 12)
call read_group("v=1,2*,4,2*5")
call check_v([1, -1, -1, 4, 5, 5], 13)
call read_group("v=1,2* n=5")
call check_v([1, -1, -1, -1, -1, -1], 14)
if (n /= 5) error stop 15
call read_group("v=6*")
call check_v([-1, -1, -1, -1, -1, -1], 16)
call read_group("n=1* m=6")
if (n /= -1 .or. m /= 6) error stop 17

! A separator directly after the `=`
call read_group("v=,2")
call check_v([-1, 2, -1, -1, -1, -1], 18)
call read_group("v=,,3,,5 n=5")
call check_v([-1, -1, 3, -1, 5, -1], 19)
if (n /= 5) error stop 20
call read_group("n=, m=6")
if (n /= -1 .or. m /= 6) error stop 21
call read_group("v=, n=5")
call check_v([-1, -1, -1, -1, -1, -1], 22)
if (n /= 5) error stop 23

! Sections, rank 2
call read_group("v(2:5)=1,,3 n=5")
call check_v([-1, 1, -1, 3, -1, -1], 24)
if (n /= 5) error stop 25
call read_group("v(6:1:-2)=1,,3")
call check_v([-1, 3, -1, -1, -1, 1], 26)
call read_group("v(2:5)=2*,3,,")
call check_v([-1, -1, -1, 3, -1, -1], 27)
call read_group("w=1,,3,2*,6")
if (any(w /= reshape([1, -1, 3, -1, -1, 6], [2, 3]))) error stop 28
call read_group("w(2,:)=1,,3")
if (any(w /= reshape([-1, 1, -1, -1, -1, 3], [2, 3]))) error stop 29

! All types
call read_group("i1=1,,3 i8=1,2*,4 r4=1.5,,3.5 r8=,2.5,2*")
if (any(i1 /= [1, -1, 3, -1]) .or. any(i8 /= [1, -1, -1, 4])) error stop 30
if (any(r4 /= [1.5, -1.0, 3.5, -1.0])) error stop 31
if (any(r8 /= [-1.0, 2.5, -1.0, -1.0])) error stop 32
call read_group("z=(1,2),,(3,4) l=F,,F,1* c='a',,'b',1*")
if (any(z /= [(1, 2), (-1, -1), (3, 4), (-1, -1)])) error stop 33
if (any(l .neqv. [.false., .true., .false., .true.])) error stop 34
if (any(c /= ['a  ', '---', 'b  ', '---'])) error stop 35
call read_group("c=2*,'',''")
if (any(c /= ['---', '---', '   ', '   '])) error stop 36
call read_group("l=2*,2*F")
if (any(l .neqv. [.true., .true., .false., .false.])) error stop 37

! Derived types
call read_group("s=,1,,3 n=5")
if (s%x /= -1 .or. any(s%y /= [1, -2, 3]) .or. n /= 5) error stop 38
call read_group("s%y=1,,3 n=5")
if (s%x /= -1 .or. any(s%y /= [1, -2, 3]) .or. n /= 5) error stop 39
call read_group("q=1,,3,,,6,,8")
if (any(q%x /= [1, -1, -1])) error stop 40
if (any(q(1)%y /= [-2, 3, -2]) .or. any(q(2)%y /= [6, -2, 8])) error stop 41
call read_group("q%x=1,,3")
if (any(q%x /= [1, -1, 3])) error stop 42
call read_group("o=1.5,,F,,'b',")
if (any(o%a /= [1.5, -3.0]) .or. any(o%c /= ['---', 'b  '])) error stop 43
if (any(o%l .neqv. [.false., .true.])) error stop 44

! Null values are counted
call read_group("v=1,2,3,4,5,,7", 1)
call read_group("v=7*", 1)
call read_group("c=2*,'',2*''", 1)

! On several records
open(10, status='scratch')
write(10, '(a)') "&g v = 1,", ",", "3, ! comment", "2*,", "6", "n = 5", "/"
call reset()
rewind(10)
read(10, nml=g)
call check_v([1, -1, 3, -1, -1, 6], 45)
if (n /= 5) error stop 46
close(10)

contains

    subroutine reset()
        v = -1; w = -1; n = -1; m = -1; i1 = -1_1; i8 = -1; r4 = -1; r8 = -1
        z = (-1, -1); l = .true.; c = '---'
        s = inner(-1, -2)
        do i = 1, 3
            q(i) = inner(-1, -2)
        end do
        do i = 1, 2
            o(i) = outer(-3.0, '---', .true.)
        end do
    end subroutine

    subroutine read_group(items, failure)
        character(*), intent(in) :: items
        integer, intent(in), optional :: failure
        character(80) :: buffer
        call reset()
        buffer = "&g "//items//" /"
        read(buffer, nml=g, iostat=ios)
        if (present(failure)) then
            if (ios == 0) error stop 50
        else
            if (ios /= 0) error stop 51
        end if
    end subroutine

    subroutine check_v(expected, code)
        integer, intent(in) :: expected(6), code
        if (any(v /= expected)) then
            print *, code, v
            error stop
        end if
    end subroutine

end program
