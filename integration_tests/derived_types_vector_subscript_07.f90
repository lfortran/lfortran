! Constant index of an array component selected through a vector subscript
! or a section, a(ids)%b(k)%v(j): k is checked against the declared bounds
! of b, not against the shape of a(ids)
program derived_types_vector_subscript_07
    implicit none
    type :: tt
        integer :: c(3)
    end type
    type :: h
        type(tt) :: f(3)
    end type
    type :: u
        integer :: v(0:3)
    end type
    type :: g
        type(u) :: b(-1:1)
    end type
    type(h) :: hs(4)
    type(g) :: a(5)
    integer :: i, j, ids(2), r2(2), r3(3)

    do i = 1, 4
        do j = 1, 3
            hs(i)%f(j)%c = 100*i + 10*j + [1, 2, 3]
        end do
    end do
    do i = 1, 5
        do j = -1, 1
            a(i)%b(j)%v = 100*i + 10*(j + 2) + [0, 1, 2, 3]
        end do
    end do

    ! index 3 of f(3) with two vector subscripts
    r2 = hs([3, 4])%f(3)%c(1)
    if (any(r2 /= [331, 431])) error stop 1
    ids = [4, 1]
    r2 = hs(ids)%f(3)%c(2)
    if (any(r2 /= [432, 132])) error stop 2
    hs(ids)%f(3)%c(2) = [-1, -2]
    if (any(hs%f(3)%c(2) /= [-2, 232, 332, -1])) error stop 3
    hs([2, 3])%f(3)%c(3) = hs([4, 1])%f(3)%c(1)
    if (any(hs%f(3)%c(3) /= [133, 431, 131, 433])) error stop 4

    ! the same through a section
    r2 = hs(3:4)%f(3)%c(1)
    if (any(r2 /= [331, 431])) error stop 5
    hs(1:2)%f(3)%c(1) = [7, 8]
    if (any(hs%f(3)%c(1) /= [7, 8, 331, 431])) error stop 6

    ! lower bound -1: index 0 lies below the shape of a([5, 2, 3])
    r3 = a([5, 2, 3])%b(0)%v(1)
    if (any(r3 /= [521, 221, 321])) error stop 7
    r3 = a([5, 2, 3])%b(-1)%v(0)
    if (any(r3 /= [510, 210, 310])) error stop 8
    a([5, 2, 3])%b(-1)%v(3) = [-5, -2, -3]
    if (any(a%b(-1)%v(3) /= [113, -2, -3, 413, -5])) error stop 9
    a([1, 4])%b(0)%v(0) = a([4, 1])%b(1)%v(3)
    if (any(a%b(0)%v(0) /= [433, 220, 320, 133, 520])) error stop 10

    ! the same through a section
    r3 = a(1:3)%b(0)%v(1)
    if (any(r3 /= [121, 221, 321])) error stop 11
    a(3:5)%b(1)%v(2) = [0, 0, 1]
    if (any(a%b(1)%v(2) /= [132, 232, 0, 0, 1])) error stop 12

    print *, "ok"
end program
