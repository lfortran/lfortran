! An element of an array component, taken from an element of an array
! component of a vector-subscripted array: a(ids)%b(k)%v(j)
module derived_types_vector_subscript_06_m
    implicit none
    type :: u
        integer :: v(3)
    end type
    type :: tt
        integer :: c(3)
        type(u) :: b(2)
    end type
contains
    subroutine set_assumed(a, ids)
        type(tt), intent(inout) :: a(:)
        integer, intent(in) :: ids(:)
        a(ids)%b(2)%v(3) = 0
    end subroutine

    function get_assumed(a, ids) result(r)
        type(tt), intent(in) :: a(:)
        integer, intent(in) :: ids(:)
        integer :: r(size(ids))
        r = a(ids)%b(2)%v(3)
    end function

    subroutine set_class(a, ids)
        class(tt), intent(inout) :: a(:)
        integer, intent(in) :: ids(:)
        a(ids)%b(2)%v(3) = 0
    end subroutine

    function get_class(a, ids) result(r)
        class(tt), intent(in) :: a(:)
        integer, intent(in) :: ids(:)
        integer :: r(size(ids))
        r = a(ids)%b(1)%v(2)
    end function
end module

program derived_types_vector_subscript_06
    use derived_types_vector_subscript_06_m
    implicit none
    type :: h
        type(tt) :: f(3)
    end type
    type(tt) :: a(4)
    type(h) :: hs(4)
    integer :: i, j, r2(2), r3(3), ids3(3)

    call init()
    ids3 = [3, 4, 1]
    r3 = a(ids3)%b(2)%v(3)
    if (any(r3 /= [-5, -6, -3])) error stop 1
    r3 = a([3, 4, 1])%b(1)%v(2)
    if (any(r3 /= [4, 5, 2])) error stop 2
    a(ids3)%b(2)%v(3) = 0
    if (any(a%b(2)%v(3) /= [0, -4, 0, 0])) error stop 3
    if (any(a%b(2)%v(2) /= [-2, -3, -4, -5])) error stop 4
    a([4, 2, 1])%b(1)%v(1) = [40, 20, 10]
    if (any(a%b(1)%v(1) /= [10, 20, 3, 40])) error stop 5

    do i = 1, 4
        do j = 1, 3
            hs(i)%f(j)%c = 100*i + 10*j + [1, 2, 3]
        end do
    end do
    r2 = hs([3, 4])%f(2)%c(3)
    if (any(r2 /= [323, 423])) error stop 6
    hs([3, 4])%f(2)%c(3) = [-1, -2]
    if (hs(3)%f(2)%c(3) /= -1) error stop 7
    if (hs(4)%f(2)%c(3) /= -2) error stop 8
    if (hs(1)%f(2)%c(3) /= 123) error stop 9
    if (hs(3)%f(3)%c(3) /= 333) error stop 10

    call init()
    r2 = get_assumed(a, [3, 1])
    if (any(r2 /= [-5, -3])) error stop 11
    r3 = get_assumed(a, ids3)
    if (any(r3 /= [-5, -6, -3])) error stop 12
    call set_assumed(a, [3, 1])
    if (any(a%b(2)%v(3) /= [0, -4, 0, -6])) error stop 13
    call set_assumed(a, ids3)
    if (any(a%b(2)%v(3) /= [0, -4, 0, 0])) error stop 14

    call init()
    r2 = get_class(a, [3, 1])
    if (any(r2 /= [4, 2])) error stop 15
    r3 = get_class(a, ids3)
    if (any(r3 /= [4, 5, 2])) error stop 16
    call set_class(a, [3, 1])
    if (any(a%b(2)%v(3) /= [0, -4, 0, -6])) error stop 17
    call set_class(a, ids3)
    if (any(a%b(2)%v(3) /= [0, -4, 0, 0])) error stop 18
    if (any(a%b(1)%v(3) /= [3, 4, 5, 6])) error stop 19
    print *, "ok"

contains

    subroutine init()
        do i = 1, 4
            a(i)%c = 0
            a(i)%b(1)%v = [i, i+1, i+2]
            a(i)%b(2)%v = -[i, i+1, i+2]
        end do
    end subroutine

end program
