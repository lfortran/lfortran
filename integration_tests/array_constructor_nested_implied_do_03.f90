program array_constructor_nested_implied_do_03
    ! Array constructors in the bounds of an implied DO loop of an output
    ! list, and in an operand or argument next to an array item
    implicit none
    integer :: v(5) = [10, 20, 30, 40, 50], w(6), m = 2, n = 3, i, j, l
    integer, allocatable :: a(:)
    character(2) :: s(5) = ["a ", "bb", "c ", "dd", "e "]
    character(60) :: line

    print *, (v(i), i=1, sum([1, m]))
    print *, (v(i), i=maxval([1, m]), sum([(l, l=1, m)]))
    write (line, '(*(g0,1x))') (v(i), i=1, sum([1, m]))
    if (line /= "10 20 30") error stop 1
    write (line, '(5i4)') (v(i), i=1, size([(l, l=1, n)]))
    if (line /= "  10  20  30") error stop 2
    write (line, *) (v(i), i=maxval([1, m]), sum([(l, l=1, m)]))
    if (adjustl(line) /= "20 30" .and. index(line, "20") == 0) error stop 3
    if (index(line, "10") /= 0 .or. index(line, "40") /= 0) error stop 4
    write (line, '(3(i3,1x,a))') (v(i), s(i), i=1, sum([1, m]))
    if (line /= " 10 a  20 bb 30 c") error stop 5
    write (line, '(5(a,1x))') (trim(s(i)), i=1, maxval([1, m]))
    if (line /= "a bb") error stop 6
    write (line, '(9i4)') ((i*j, i=1, sum([(1, l=1, j)])), j=1, n)
    if (line /= "   1   2   4   3   6   9") error stop 7

    w(:3) = [-v(1:2), sum([(sum([(i*j, i=1, 2)]), j=1, 3)])]
    if (any(w(:3) /= [-10, -20, 18])) error stop 8
    w(:4) = [v(1:2), 2*sum([(sum([(i*j, i=1, 2)]), j=1, 3)]) + 1, 7]
    if (any(w(:4) /= [10, 20, 37, 7])) error stop 9
    allocate (a(2))
    a = [1, 2]
    call append(a)
    if (size(a) /= 3) error stop 10
    if (any(a /= [1, 2, 21])) error stop 11
    print *, "ok"
contains
    subroutine append(b)
        integer, allocatable, intent(inout) :: b(:)
        integer, allocatable :: c(:)
        allocate (c(size(b) + 1))
        c = [b, sum([(sum([(k(i, j), i=1, 2)]), j=1, 2)]) + maxval([(k(1, j), j=1, 2)])]
        call move_alloc(c, b)
    end subroutine
    pure integer function k(p, q)
        integer, intent(in) :: p, q
        k = p*q + 2
    end function
end program
