! Arrays of len PDTs: non-default lower bounds and sections, component
! references through whole arrays and sections (x(1:3)%a(i), x%a(i)) when
! the len is only known at run time, including inside DO CONCURRENT, and
! intrinsic formatted output of a whole PDT array (only components are
! written, type parameters are not) into an internal file (9.4.2 C919,
! 9.5, 11.1.7.5, 12.6.3).
module pdt_len_17_m
    implicit none
    type :: pdt(n)
        integer, len :: n
        integer :: a(n)
    end type
contains
    subroutine run(n)
        integer, intent(in) :: n
        integer :: i, j
        character(len=100) :: line
        block
            type(pdt(n)) :: x(3)
            if (x(1)%n /= n .or. size(x(3)%a) /= n) error stop "block x"
            do concurrent (i = 1:n)
                x(1:3)%a(i) = i
            end do
            do j = 1, 3
                if (any(x(j)%a /= [(i, i = 1, n)])) error stop "x(j)%a"
            end do
            write(line, "(*(g0:1x))") x
            if (n == 3) then
                if (line /= "1 2 3 1 2 3 1 2 3") error stop "formatted output of x"
            end if
            if (sum(x(2:3)%a(n)) /= 2*n) error stop "x(2:3)%a(n)"
            x%a(1) = [10, 20, 30]
            if (any(x%a(1) /= [10, 20, 30])) error stop "x%a(1)"
        end block
    end subroutine
end module

program pdt_len_17
    use pdt_len_17_m
    implicit none
    type(pdt(2)) :: y(0:4)
    type(pdt(3)) :: z(-1:1, 2:3)
    integer :: i

    if (lbound(y, 1) /= 0 .or. ubound(y, 1) /= 4 .or. size(y) /= 5) error stop "y bounds"
    if (y(0)%n /= 2 .or. y(4)%n /= 2) error stop "y(i)%n"
    do i = 0, 4
        y(i)%a = [i, 10*i]
    end do
    if (any(y%a(1) /= [0, 1, 2, 3, 4])) error stop "y%a(1)"
    if (any(y(0:1)%a(2) /= [0, 10])) error stop "y(0:1)%a(2)"
    if (any(y(4:0:-2)%a(1) /= [4, 2, 0])) error stop "y(4:0:-2)%a(1)"
    if (size(y(1:3)) /= 3) error stop "size(y(1:3))"
    if (any(lbound(z) /= [-1, 2]) .or. any(ubound(z) /= [1, 3])) error stop "z bounds"
    z(-1, 2)%a = [1, 2, 3]
    z(1, 3)%a = 7
    if (z(-1, 2)%a(3) /= 3 .or. z(1, 3)%a(2) /= 7) error stop "z elements"
    if (any(shape(z(:, 3)) /= [3])) error stop "shape(z(:,3))"

    call run(3 + command_argument_count())
    call run(1)
    call run(5)

    print *, "ok"
end program
