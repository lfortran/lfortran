module sequence_assoc_09_mod
    ! A section is passed to an explicit-shape dummy that has constant and
    ! run-time extents. The dummy can have another shape than the section.
    implicit none
    integer :: ncol = 2
contains

    subroutine last_run_time(x, n, r)
        integer, intent(in) :: n
        integer, intent(in) :: x(3, n)
        integer, intent(out) :: r(:)
        r = [x]
    end subroutine

    subroutine first_run_time(x, n, r)
        integer, intent(in) :: n
        integer, intent(in) :: x(n, 3)
        integer, intent(out) :: r(:)
        r = [x]
    end subroutine

    subroutine module_extent(x, r)
        integer, intent(in) :: x(3, ncol)
        integer, intent(out) :: r(:)
        r = [x]
    end subroutine

    subroutine lower_bound(x, n)
        integer, intent(in) :: n
        real, intent(inout) :: x(0:2, n, 1)
        x(2, n, 1) = -1.0
    end subroutine

    subroutine characters(x, n, s)
        integer, intent(in) :: n
        character(len=2), intent(in) :: x(3, n)
        character(len=*), intent(out) :: s
        s = x(1, 1) // x(3, 1) // x(1, n) // x(3, n)
    end subroutine

    subroutine extent_from_element(x, n, r)
        integer, intent(in) :: n(2)
        integer, intent(in) :: x(3, n(2))
        integer, intent(out) :: r(:)
        r = [x]
    end subroutine

    integer function total(x, k)
        integer, intent(in) :: k(:)
        integer, intent(in) :: x(3, size(k))
        total = sum(x)
    end function

end module

program sequence_assoc_09
    use sequence_assoc_09_mod
    implicit none
    integer :: a(4, 6), r(6), i, n
    integer, parameter :: expected(6) = [1, 3, 9, 11, 17, 19]
    real :: b(4, 6, 2)
    character(len=2) :: c(4, 6)
    character(len=8) :: s

    a = reshape([(i, i=1, 24)], [4, 6])
    n = 2
    call last_run_time(a(::2, ::2), n, r)
    if (any(r /= expected)) error stop 1
    call first_run_time(a(::2, ::2), n, r)
    if (any(r /= expected)) error stop 2
    call module_extent(a(::2, ::2), r)
    if (any(r /= expected)) error stop 3
    call last_run_time(a(4:1:-2, 1:5:2), n, r)
    if (any(r /= [4, 2, 12, 10, 20, 18])) error stop 4
    call last_run_time(a(:, 2:3), n, r)
    if (any(r /= [5, 6, 7, 8, 9, 10])) error stop 5

    b = 1.0
    call lower_bound(b(::2, ::3, 2:2), 1)
    if (b(1, 4, 2) /= -1.0 .or. count(b < 0.0) /= 1) error stop 6

    do i = 1, 6
        c(:, i) = achar(96 + i) // ["1", "2", "3", "4"]
    end do
    call characters(c(::2, ::2), n, s)
    if (s /= "a1c1c3e3") error stop 7

    if (total(a(::2, ::2), a(1:2, 1)) /= 60) error stop 8
    if (total(a(::2, ::2), a(1:3:2, 1)) /= 60) error stop 9
    call extent_from_element(a(::2, ::2), [1, n], r)
    if (any(r /= expected)) error stop 10
    print *, "ok"
end program
