program data_main_program_02
! Whole arrays of character and derived types, and implied DO loops, in the
! DATA statements of a main program: every element has its own value, also
! when the arrays are passed to procedures, pointed to and changed.
implicit none
type :: point
    integer :: i, j
end type
type :: nested
    type(point) :: p(2)
    character(4) :: name
end type
integer :: i
character(5), target :: words(500)
character(2) :: table(2, 2)
type(point) :: points(500)
type(nested) :: nests(2)
real(8) :: x(3000)
character(5), pointer :: view(:)
data words /300*"x", 200*"abcdefg"/
data table /"a", "bc", "def", "g"/
data points /499*point(1, 2), point(3, 4)/
data nests /nested([point(1, 2), point(3, 4)], "ab"), &
    nested([point(5, 6), point(7, 8)], "cd")/
data (x(i), i = 1, 10) /10*2.5d0/, (x(i), i = 11, 3000) /2990*1.5d0/

if (any(words(:300) /= "x") .or. any(words(301:) /= "abcde")) error stop 1
if (iachar(words(1)(2:2)) /= 32) error stop 2
if (table(1, 1) /= "a " .or. table(2, 1) /= "bc") error stop 3
if (table(1, 2) /= "de" .or. table(2, 2) /= "g ") error stop 4
if (any(points(:499)%i /= 1) .or. points(500)%j /= 4) error stop 5
if (nests(1)%p(2)%i /= 3 .or. nests(2)%p(1)%j /= 6) error stop 6
if (nests(1)%name /= "ab" .or. nests(2)%name /= "cd") error stop 7
if (any(x(:10) /= 2.5d0) .or. any(x(11:) /= 1.5d0)) error stop 8

view => words
view(3) = "new"
call change(words, points, nests)
if (words(1) /= "x" .or. words(2) /= "arg" .or. words(3) /= "new") error stop 9
if (any(words(4:300) /= "x")) error stop 10
if (points(1)%i /= 1 .or. points(2)%i /= 9 .or. points(3)%i /= 1) error stop 11
if (nests(1)%name /= "ab" .or. nests(2)%name /= "arg") error stop 12
if (nests(1)%p(1)%i /= 1 .or. nests(2)%p(1)%i /= 9) error stop 13
print *, "PASS"

contains

    subroutine change(w, p, q)
        character(*), intent(inout) :: w(:)
        type(point), intent(inout) :: p(:)
        type(nested), intent(inout) :: q(:)
        if (len(w) /= 5 .or. size(w) /= 500) error stop 14
        w(2) = "arg"
        p(2)%i = 9
        q(2)%name = "arg"
        q(2)%p(1)%i = 9
    end subroutine

end program
