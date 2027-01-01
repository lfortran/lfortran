! In a list-directed READ from an internal file, a parenthesis in an undelimited
! character value is an ordinary character: only a separator ends the value.
program read_list_directed_string_paren_01
    implicit none
    character(12) :: s
    character(8) :: f, c(3), c1, c2, c3
    character(4) :: u(3)
    integer :: n, k

    s = '(1)x.dat 5'
    read(s, *) f, n
    if (f /= '(1)x.dat' .or. n /= 5) error stop 1
    s = '(a)b c (d,e)'
    read(s, *) c1, c2, c3
    if (c1 /= '(a)b' .or. c2 /= 'c' .or. c3 /= '(d') error stop 2
    read(s, *) c
    if (any(c /= [character(8) :: '(a)b', 'c', '(d'])) error stop 3
    c = ''
    read(s, *) (c(k), k = 1, 3)
    if (any(c /= [character(8) :: '(a)b', 'c', '(d'])) error stop 4

    s = '2*(a)b c'
    read(s, *) c
    if (any(c /= [character(8) :: '(a)b', '(a)b', 'c'])) error stop 5
    read(s, *) c1, c2, c3
    if (c1 /= '(a)b' .or. c2 /= '(a)b' .or. c3 /= 'c') error stop 6
    s = '2*(a b'
    read(s, *) c
    if (any(c /= [character(8) :: '(a', '(a', 'b'])) error stop 7

    u = ['(a)b', '(c d', 'e)  ']
    read(u, *) c
    if (any(c /= [character(8) :: '(a)b', '(c', 'd'])) error stop 8
    read(u, *) c1, c2, c3, f
    if (c1 /= '(a)b' .or. c2 /= '(c' .or. c3 /= 'd' .or. f /= 'e)') error stop 9

    print *, "ok"
end program
