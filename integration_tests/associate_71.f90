! An element of an array component of each element of an array of
! derived-type objects, x(:)%a(3), as an ASSOCIATE selector: the associate
! name is an array that is defined through it, and defining the associate
! name defines the selected elements.
program associate_71
    implicit none
    type :: t
        integer :: a(3)
    end type
    type :: u
        real :: b(2, 2)
    end type
    type(t) :: x(4)
    type(u) :: y(3)
    integer :: i
    do i = 1, 4
        x(i)%a = [i, 2*i, 3*i]
    end do
    associate (third => x(:)%a(3))
        if (size(third) /= 4) error stop 1
        if (any(third /= [3, 6, 9, 12])) error stop 2
        third = 0
    end associate
    if (any(x(:)%a(3) /= 0)) error stop 3
    if (any(x(:)%a(2) /= [2, 4, 6, 8])) error stop 4
    associate (odd => x(1:4:2)%a(1))
        if (any(odd /= [1, 3])) error stop 5
        odd = odd + 10
    end associate
    if (any(x(:)%a(1) /= [11, 2, 13, 4])) error stop 6
    do i = 1, 3
        y(i)%b = i
    end do
    associate (corner => y%b(2, 1))
        if (any(corner /= [1.0, 2.0, 3.0])) error stop 7
        corner = -1.0
    end associate
    if (any(y%b(2, 1) /= -1.0)) error stop 8
    if (any(y%b(1, 1) /= [1.0, 2.0, 3.0])) error stop 9
    print *, "ok"
end program
