! The size of an array constructor with its own implied DO loop, in an item of
! an implied DO loop in a constant expression
module implied_do_item_size_03_mod
    implicit none
    integer, private :: i, k
    integer, parameter :: m(2) = [(size([(i, k = 1, 3)]) + i, i = 1, 2)]
end module

program implied_do_item_size_03
    use implied_do_item_size_03_mod
    implicit none
    integer :: i, k
    integer, parameter :: a(2) = [(size([(i, k = 1, 3)]) + i, i = 1, 2)]
    logical, parameter :: c(2) = [(mod(size([(i, k = 1, 3)]) + i, 2) == 0, i = 1, 2)]
    real :: d(2) = [(real(size([(i, k = 1, 3)]) + i), i = 1, 2)]
    if (any(m /= [4, 5])) error stop 1
    if (any(a /= [4, 5])) error stop 2
    if (.not. c(1)) error stop 3
    if (c(2)) error stop 4
    if (any(d /= [4.0, 5.0])) error stop 5
    call s
    print *, "ok"
contains
    subroutine s
        integer :: j, l
        integer, parameter :: e(2) = [(size([(j, l = 1, 3)]) - j, j = 1, 2)]
        integer :: f(2) = [(size([(j, l = 1, 3)])*j, j = 1, 2)]
        if (any(e /= [2, 1])) error stop 6
        if (any(f /= [3, 6])) error stop 7
    end subroutine
end program
