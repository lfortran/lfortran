program struct_constant_06
    ! Constant elements of an array of structures that have a large component
    ! and a character component
    implicit none
    type :: item_t
        integer :: k
        integer :: f(100000)
        character(4) :: c
        real(8) :: x(20000)
    end type
    integer, parameter :: w(100000) = 7
    type(item_t), save :: v(2) = [item_t(1, w, 'xy', 0d0), item_t(2, 5, 'abcd', 2d0)]
    type(item_t) :: a
    call check(v(1), 1, 7, 'xy  ', 0d0)
    call check(v(2), 2, 5, 'abcd', 2d0)
    a = item_t(3, w, 'z', 4d0)
    call check(a, 3, 7, 'z   ', 4d0)
    v(1)%c = 'new'
    v(1)%f(100000) = 8
    call check(v(2), 2, 5, 'abcd', 2d0)
    if (v(1)%c /= 'new' .or. v(1)%f(99999) /= 7 .or. v(1)%f(100000) /= 8) error stop 5
contains
    subroutine check(item, k, f, c, x)
        type(item_t), intent(in) :: item
        integer, intent(in) :: k, f
        character(4), intent(in) :: c
        real(8), intent(in) :: x
        if (item%k /= k) error stop 1
        if (any(item%f /= f)) error stop 2
        if (item%c /= c) error stop 3
        if (any(item%x /= x)) error stop 4
    end subroutine
end program
