program namelist_element_01
! Namelist READ: several values after an array element continue with the
! following elements of the array (extension of GFortran and older compilers)
implicit none
type :: t
    integer :: x
    integer :: y(3)
end type
integer :: v(6), w(2,3), h(4,2), z(-1:2), n, ios
integer, target :: t7(7)
integer, pointer :: p(:)
real(8) :: r(4)
logical :: l(3)
character(3) :: c(4)
type(t) :: s, q(3)
character(40) :: line
namelist /g/ v, w, h, p, z, n, r, l, c, s, q

p => t7

! The values stop at the next name
call read_g("&g v(3)=1,2,3 n=5/")
if (ios /= 0) error stop 1
if (any(v /= [0, 0, 1, 2, 3, 0]) .or. n /= 5) error stop 2

! One value changes one element
call read_g("&g v(3)=1 n=5/")
if (ios /= 0) error stop 3
if (any(v /= [0, 0, 1, 0, 0, 0]) .or. n /= 5) error stop 4

! Up to the last element, blanks as separators, repeat counts
call read_g("&g v(4)=1 2 3 n=5/")
if (ios /= 0) error stop 5
if (any(v /= [0, 0, 0, 1, 2, 3]) .or. n /= 5) error stop 6
call read_g("&g v(2)=3*7, 8, n=2/")
if (ios /= 0) error stop 7
if (any(v /= [0, 7, 7, 7, 8, 0]) .or. n /= 2) error stop 8

! Other types and a lower bound that is not 1
call read_g("&g z(0)=4,5, r(2)=1.5,2.5, l(2)=T,T, c(2)='a','b' n=3/")
if (ios /= 0) error stop 9
if (any(z /= [0, 4, 5, 0]) .or. n /= 3) error stop 10
if (any(abs(r - [0d0, 1.5d0, 2.5d0, 0d0]) > 1d-12)) error stop 11
if (l(1) .or. .not. l(2) .or. .not. l(3)) error stop 12
if (c(1) /= '-' .or. c(2) /= 'a' .or. c(3) /= 'b' .or. c(4) /= '-') error stop 13

! Rank 2 from the start of a column
call read_g("&g w(1,2)=1,2,3 n=4/")
if (ios /= 0) error stop 14
if (any(reshape(w, [6]) /= [0, 0, 1, 2, 3, 0]) .or. n /= 4) error stop 15

! Rank 2 from the middle of a column: up to the end of the column
call read_g("&g h(2,1)=1,2,3 n=4/")
if (ios /= 0) error stop 28
if (any(reshape(h, [8]) /= [0, 1, 2, 3, 0, 0, 0, 0]) .or. n /= 4) error stop 29
call read_g("&g h(3,2)=1,2 n=4/")
if (ios /= 0) error stop 30
if (any(reshape(h, [8]) /= [0, 0, 0, 0, 0, 0, 1, 2]) .or. n /= 4) error stop 31

! Null values
call read_g("&g v(3)=1,, n=2/")
if (ios /= 0) error stop 32
if (any(v /= [0, 0, 1, 0, 0, 0]) .or. n /= 2) error stop 33
call read_g("&g v(3)=1,,4 n=2/")
if (ios /= 0) error stop 34
if (any(v /= [0, 0, 1, 0, 4, 0]) .or. n /= 2) error stop 35
v = 9
line = "&g v(3)=1,2*,4 n=2/"
read(line, nml=g, iostat=ios)
if (ios /= 0) error stop 36
if (any(v /= [9, 9, 1, 9, 9, 4]) .or. n /= 2) error stop 37
call read_g("&g v(3)=,5 n=2/")
if (ios /= 0) error stop 38
if (any(v /= [0, 0, 0, 5, 0, 0]) .or. n /= 2) error stop 39

! Array pointers that are not contiguous
p => t7(1:7:3)
call read_g("&g p(2)=1,2 n=3/")
if (ios /= 0) error stop 40
if (any(t7 /= [0, 0, 0, 1, 0, 0, 2]) .or. n /= 3) error stop 41
p => t7(5:3:-1)
call read_g("&g p(1)=1,2,3 n=3/")
if (ios /= 0) error stop 42
if (any(t7 /= [0, 0, 3, 2, 1, 0, 0]) .or. n /= 3) error stop 43

! Array components
call read_g("&g s%y(2)=1,2 n=6/")
if (ios /= 0) error stop 16
if (s%x /= 0 .or. any(s%y /= [0, 1, 2]) .or. n /= 6) error stop 17
call read_g("&g q(2)%y(2)=1,2 n=7/")
if (ios /= 0) error stop 18
if (any(q(2)%y /= [0, 1, 2]) .or. any(q(3)%y /= 0) .or. n /= 7) error stop 19

! Too many values are errors, also in array sections and in the
! components of one element of an array of derived type
call read_g("&g v(5)=1,2,3 n=5/")
if (ios == 0) error stop 20
call read_g("&g v(5)=3*1 n=5/")
if (ios == 0) error stop 21
call read_g("&g v(2:3)=1,2,3 n=5/")
if (ios == 0) error stop 22
if (v(4) /= 0) error stop 23
call read_g("&g q(1)%y(2)=1,2,3 n=5/")
if (ios == 0) error stop 24
if (any(q(2)%y /= 0)) error stop 25
call read_g("&g q(2)%x=1,2 n=5/")
if (ios == 0) error stop 26
if (q(3)%x /= 0) error stop 27

contains

    subroutine read_g(input)
        character(*), intent(in) :: input
        integer :: i
        v = 0; w = 0; h = 0; t7 = 0; z = 0; n = 0; r = 0; l = .false.; c = '-'
        s%x = 0
        s%y = 0
        do i = 1, 3
            q(i)%x = 0
            q(i)%y = 0
        end do
        read(input, nml=g, iostat=ios)
    end subroutine

end program
