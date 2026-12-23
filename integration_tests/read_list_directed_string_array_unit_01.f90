! The end of a record separates values in a list-directed READ from a character
! array, also when the values fill the records. A delimited character constant
! continues in the next record.
program read_list_directed_string_array_unit_01
    implicit none
    character(4) :: u(3), a, b, c(3)
    character(2) :: v(4)
    character(12) :: x, y(2)
    integer :: i(4), i1, i2, k, ios
    real :: r(4)
    logical :: l(4)

    u = ['abcd', 'efgh', 'ij  ']
    read(u, *) a, b
    if (a /= 'abcd' .or. b /= 'efgh') error stop 1
    read(u, *) c
    if (any(c /= u)) error stop 2
    c = ''
    read(u, *) (c(k), k = 1, 3)
    if (any(c /= u)) error stop 3
    c = 'old'
    read(u(1:2), *, iostat=ios) c
    if (.not. is_iostat_end(ios)) error stop 4
    if (c(1) /= 'abcd' .or. c(2) /= 'efgh' .or. c(3) /= 'old') error stop 5
    u = ['2*ab', 'a,b ', 'c/de']
    a = 'old'
    b = 'old'
    read(u, *) c, a, b
    if (any(c /= [character(4) :: 'ab', 'ab', 'a'])) error stop 6
    if (a /= 'b' .or. b /= 'c') error stop 7
    u = ['(a b', 'c) d', '(e,f']
    read(u, *) c, a, b
    if (any(c /= [character(4) :: '(a', 'b', 'c)'])) error stop 16
    if (a /= 'd' .or. b /= '(e') error stop 17

    v = ['12', '34', ' 5', '6 ']
    read(v, *) i1, i2
    if (i1 /= 12 .or. i2 /= 34) error stop 8
    read(v, *) i
    if (any(i /= [12, 34, 5, 6])) error stop 9
    i = 0
    read(v, *) (i(k), k = 1, size(v))
    if (any(i /= [12, 34, 5, 6])) error stop 10
    i = 0
    read(v, *) (i(k), i(k + 2), k = 1, 2)
    if (any(i /= [12, 5, 34, 6])) error stop 11
    read(v, *) r
    if (any(r /= [12, 34, 5, 6])) error stop 12
    v = ['1 ', '2 ', 'T ', ' F']
    read(v(3:4), *) l(1:2)
    if (.not. l(1) .or. l(2)) error stop 13

    ! A delimited constant continues in the next record
    u = ["'abc", "d ef", "' g "]
    read(u, *) x, a
    if (x /= 'abcd ef' .or. a /= 'g') error stop 14
    u = ["'x' ", "'abc", "de' "]
    read(u, *) y
    if (y(1) /= 'x' .or. y(2) /= 'abcde') error stop 15

    ! The end of a record does not split a doubled delimiter
    u = ["'ab'", "'cd'", "'e' "]
    read(u, *) a, b
    if (a /= 'ab' .or. b /= 'cd') error stop 18
    read(u, *) c
    if (any(c /= [character(4) :: 'ab', 'cd', 'e'])) error stop 19
    u = ["2*''", "''  ", "'f' "]
    c = 'old'
    read(u, *) c, a
    if (any(c /= '') .or. a /= 'f') error stop 20
    u = ["'a''", "b'  ", "'g' "]
    read(u, *) a, b
    if (a /= "a'b" .or. b /= 'g') error stop 21

    print *, "ok"
end program
