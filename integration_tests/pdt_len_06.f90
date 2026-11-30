! Character components that depend on len parameters: character(len=n)
! scalars, arrays of character(len=n) with extent m, character(len=n+m),
! the "* char-length" override in a component-decl, len() with KIND=,
! substrings, %len inquiry on a component, padding/truncation on
! assignment, and len() of a component in a constant expression
! (7.5.4.1, 9.4.5, 10.1.12, 16.9.122).
module pdt_len_06_m
    implicit none
    type :: strs(n, m)
        integer, len :: n, m
        character(len=n) :: one, two*3, three*(n + 1)
        character(len=n) :: list(m)
        character(len=n + m) :: joined
    end type
end module

program pdt_len_06
    use pdt_len_06_m
    implicit none
    type(strs(4, 2)) :: x
    type(strs(2, 3)) :: y
    integer, parameter :: lx = len(x%one)
    integer :: i

    if (lx /= 4) error stop "named constant from len(x%one)"
    if (len(x%one) /= 4) error stop "len(one)"
    if (len(x%two) /= 3) error stop "len(two)"
    if (len(x%three) /= 5) error stop "len(three)"
    if (x%one%len /= 4) error stop "one%len"
    if (len(x%list) /= 4 .or. size(x%list) /= 2) error stop "list"
    if (len(x%joined) /= 6) error stop "len(joined)"
    if (len(x%one, kind=8) /= 4_8) error stop "len kind=8"
    if (kind(len(x%one, kind=8)) /= 8) error stop "kind(len kind=8)"

    x%one = "abcd"
    x%two = "uvwxyz"
    x%three = "pq"
    x%list(1) = "first"
    x%list(2) = "2nd"
    x%joined = x%one // x%list(2)(1:2)

    if (x%two /= "uvw") error stop "two truncated"
    if (x%three /= "pq   ") error stop "three padded"
    if (x%list(1) /= "firs") error stop "list(1) truncated"
    if (x%list(2) /= "2nd ") error stop "list(2) padded"
    if (x%joined /= "abcd2n") error stop "joined"
    if (len(x%one(2:3)) /= 2) error stop "len of substring"
    if (x%one(2:3) /= "bc") error stop "substring value"
    if (len(x%list(2)(2:)) /= 3) error stop "len of element substring"
    if (x%list(1)(x%n:x%n) /= "s") error stop "substring with inquiry bounds"
    if (len([x%list(1), x%list(2)]) /= 4) error stop "len in array constructor"

    y%one = "abc"
    y%two = "de"
    y%three = "fghi"
    y%list = ["p", "q", "r"]
    y%joined = "xyzw"
    if (y%one /= "ab") error stop "y%one"
    if (y%two /= "de ") error stop "y%two"
    if (y%three /= "fgh") error stop "y%three"
    if (any(y%list /= ["p ", "q ", "r "])) error stop "y%list"
    if (y%joined /= "xyzw ") error stop "y%joined"
    do i = 1, y%m
        if (len_trim(y%list(i)) /= 1) error stop "len_trim(y%list)"
    end do
    if (repeat("*", len(y%joined)) /= "*****") error stop "repeat(len)"

    print *, "ok"
end program
