! A function called in the input list of a READ uses the values that the same
! statement has read before it. With --fast, the call must not be inlined
! before the statement.
module read_inline_function_01_m
    implicit none
contains
    integer function f(k)
        integer, intent(in) :: k
        f = k
    end function

    integer function next(k)
        integer, intent(in) :: k
        next = f(k) + 1
    end function
end module

program read_inline_function_01
    use read_inline_function_01_m
    implicit none
    integer :: i, n, u, v, a(6)
    integer(8) :: j
    character(20) :: s

    open(newunit=u, status='scratch', form='unformatted')
    write(u) 3, 11, 12, 13
    write(u) 3, 11, 12, 13
    write(u) 3, 11
    write(u) 3, 11
    write(u) 11, 12, 13
    rewind(u)

    ! The bound of an implied-do loop
    n = 1
    a = 0
    read(u) n, (a(i), i=1,f(n))
    if (any(a /= [11, 12, 13, 0, 0, 0])) error stop 1
    n = 1
    a = 0
    read(u) n, (a(j), j=1_8,int(n, 8))
    if (any(a /= [11, 12, 13, 0, 0, 0])) error stop 2
    ! A subscript, also with a function that calls another one
    n = 1
    a = 0
    read(u) n, a(f(n))
    if (any(a /= [0, 0, 11, 0, 0, 0])) error stop 3
    n = 1
    a = 0
    read(u) n, a(next(n))
    if (any(a /= [0, 0, 0, 11, 0, 0])) error stop 4
    ! A subscript that uses the variable of the loop
    n = 3
    a = 0
    i = 6
    read(u) (a(next(i)), i=1,n)
    if (any(a /= [0, 11, 12, 13, 0, 0])) error stop 5
    close(u)

    s = '3 11 12 13'
    n = 1
    a = 0
    read(s, *) n, (a(i), i=1,f(n))
    if (any(a /= [11, 12, 13, 0, 0, 0])) error stop 6
    n = 1
    a = 0
    read(s, *) n, a(f(n)), a(next(n))
    if (any(a /= [0, 0, 11, 12, 0, 0])) error stop 7

    ! The unit is given by a function, too
    open(newunit=v, status='scratch')
    write(v, '(a)') ' 1 2 3'
    rewind(v)
    n = 3
    a = 0
    i = 6
    read(f(v), '(3i2)') (a(next(i)), i=1,n)
    if (any(a /= [0, 1, 2, 3, 0, 0])) error stop 8
    close(v)
    print *, "ok"
end program
