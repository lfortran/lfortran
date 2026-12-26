! What an item of a READ needs is lowered like any other statement: host
! association, functions only used here, functions with array arguments and
! array results, constructors, substrings, complex parts, BLOCK and recursion.
module read_item_order_04_m
implicit none
type :: node
    integer, pointer :: v(:) => null()
    integer :: first = 1
end type
contains
    pure integer function only_here(k)
        integer, intent(in) :: k
        only_here = k + 1
    end function
    pure integer function total(v)
        integer, intent(in) :: v(:)
        total = sum(v)
    end function
    pure function upto(k) result(r)
        integer, intent(in) :: k
        integer :: r(k), i
        r = [(i, i=1,k)]
    end function
    recursive subroutine nested(depth, sums)
        integer, intent(in) :: depth
        integer, intent(inout) :: sums
        character(20) :: line
        integer :: n, i, a(5)
        write(line, "(5(i0,1x))") 2, depth, 1
        a = 0; n = 1
        read(line, *) n, (a(i), i=1,n)
        if (depth > 1) call nested(depth - 1, sums)
        sums = sums + sum(a) + 10*i
    end subroutine
end module

program read_item_order_04
use read_item_order_04_m
implicit none
integer, target :: a(6)
integer :: n, m, offset, i, sums
character(40) :: line
character(6) :: s(2)
complex :: z(2)
type(node) :: t(2)
integer, allocatable :: none(:)
character(2) :: names(3, 2)
integer :: k, stride
logical(1) :: flags(3)
integer(2) :: short(2)
integer(1) :: tiny(2)

! Host association, also for the item
offset = 2
call by_host("4 5 6")
if (n /= 4 .or. any(a /= [0, 0, 5, 6, 0, 0])) error stop
! Functions with array arguments and results
line = "1 2 3 7 8 9"
n = 0; a = 0
read(line, *) a(1:3), a(total(a(1:2))+1), a(only_here(total([a(1), a(3)]))), m
if (any(a /= [1, 2, 3, 7, 8, 0]) .or. m /= 9) error stop
line = "3 4 5 6"
n = 1; a = 0
read(line, *) n, a(upto(n))
if (any(a /= [4, 5, 6, 0, 0, 0])) error stop
line = "2 4 5 6"
n = 1; a = 0
read(line, *) n, a(sum([(i, i=1,n)]):4)
if (any(a /= [0, 0, 4, 5, 0, 0])) error stop
! A loop without iterations does not use its array
line = "0 7 -1 8"
read(line, *) n, (none(i), i=1,n), m, (t(i)%v(1), i=1,n), k, (none(i), i=5,k), stride
if (n /= 0 .or. m /= 7 .or. k /= -1 .or. stride /= 8 .or. i /= 5) error stop
! Characters: contiguous, strided and in a component
line = "3 ab cd ef 'gh' ij kl"
names = "--"
read(line, *) n, (names(i, 1), i=1,n), (names(2, i), i=2,1,-1), (names(i, 2), i=1,1)
if (any(names(:, 1) /= ["ab", "ij", "ef"]) .or. any(names(:, 2) /= ["kl", "gh", "--"])) error stop
! Kinds of integers and logicals
line = "2 T F T 5 6 7"
n = 1; flags = .false.; short = 0; tiny = 0
read(line, *) n, flags(1:n), flags(n+1), short(:n), (tiny(i), i=n,n)
if (.not. flags(1) .or. flags(2) .or. .not. flags(3)) error stop
if (any(short /= [5, 6]) .or. any(tiny /= [0, 7])) error stop
! Substrings and complex parts
line = "2 'xy' 'zw' 1.5 2.5"
n = 1; s = "------"; z = 0
read(line, *) n, (s(i)(n:n+1), i=1,n), z(1:n)%im
if (s(1) /= "-xy---" .or. s(2) /= "-zw---" .or. any(z%im /= [1.5, 2.5])) error stop
! Pointer components, a strided target
a = 0
t(1)%v => a(1:5:2)
t(2)%v => a(2:6:2)
line = "2 3 1 2 3 4"
n = 1; m = 1
read(line, *) t(1)%first, m, ((t(n)%v(i), i=t(1)%first,m), n=1,2)
if (any(a /= [0, 0, 1, 3, 2, 4]) .or. i /= 4 .or. n /= 3) error stop
block
    integer :: k, b(3)
    line = "2 8 9"
    k = 1; b = 0
    read(line, *) k, b(only_here(1):only_here(k))
    if (any(b /= [0, 8, 9])) error stop
end block
sums = 0
call nested(3, sums)
if (sums /= 6 + 3 + 90) error stop
print *, "ok"
contains
    subroutine by_host(text)
        character(*), intent(in) :: text
        n = 1; a = 0
        read(text, *) n, a(from_host(1):from_host(n-2))
    end subroutine
    integer function from_host(k)
        integer, intent(in) :: k
        from_host = offset + k
        if (k == 1) from_host = offset + 1
        if (n /= 4) from_host = 1
    end function
end program
