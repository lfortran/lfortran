! The size of an implied-do whose item is an array section, in a declaration
program implied_do_section_01
    implicit none
    integer, parameter :: a(5) = [1, 2, 3, 4, 5]
    integer :: i, j
    integer :: d1(size([(a(i:i+1), i = 1, 3)]))
    integer :: d2(size([(a(1:i), (j, j = 1, i), i = 1, 3)]))
    integer :: d3(size([(a(i:3), i = 1, 5)]))
    if (size(d1) /= 6) error stop 1
    if (size(d2) /= 12) error stop 2
    if (size(d3) /= 6) error stop 3
    call implied_do_section_01_sub([1, 2, 3, 4, 5], &
        reshape([1, 2, 3, 4, 5, 6], [2, 3]))
    print *, size(d1), size(d2), size(d3)
contains
    subroutine implied_do_section_01_sub(x, m)
        integer, intent(in) :: x(:), m(:,:)
        integer :: e1(size([(x(i:i+1), i = 1, 3)]))
        integer :: e2(size([(x(1:i), (j, j = 1, i), i = 1, 3)]))
        integer :: e3(size([(x(i:), i = 1, 3)]))
        integer :: e4(size([(m(:, i), i = 1, 3)]))
        integer :: e5(size([(m(1, i:), 0, i = 1, 3)]))
        integer :: e6(size([(x, i = 1, 3)]))
        integer :: e7(size([(x(1:5:i), i = 1, 3)]))
        print *, size(e1), size(e2), size(e3), size(e4), size(e5), size(e6), size(e7)
        if (size(e1) /= 6) error stop 11
        if (size(e2) /= 12) error stop 12
        if (size(e3) /= 12) error stop 13
        if (size(e4) /= 6) error stop 14
        if (size(e5) /= 9) error stop 15
        if (size(e6) /= 15) error stop 16
        if (size(e7) /= 10) error stop 17
        if (size([(x(i:i+1), i = 1, 3)]) /= 6) error stop 18
    end subroutine
end program
