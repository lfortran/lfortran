! The results of a function and of its ENTRY with the same characteristics are
! the same variable: overlapping assignments between them (#16255).
module entry_result_storage_02_mod
    implicit none
    type :: t
        real :: w(3)
    end type
contains
    function f() result(r)
        real :: r(3), s(3)
    entry g() result(s)
        s = [1.0, 2.0, 3.0]
        r = s(3:1:-1)
    end function

    function ft() result(r)
        type(t) :: r, s
    entry gt() result(s)
        s%w = [1.0, 2.0, 3.0]
        r%w = s%w(3:1:-1)
    end function

    ! One statement for each `form`
    function first(x, form) result(r)
        real, intent(in) :: x(4)
        integer, intent(in) :: form
        real :: r(4), s(4)
        integer :: i, idx(4)
        r = x + form
        return
    entry second(x, form) result(s)
        s = x
        idx = [4, 3, 2, 1]
        select case (form)
        case (1)
            r = s*s(1) + 1
        case (2)
            r = mod(x, s(2)) + s(1)
        case (3)
            r = cshift(s, 1)
        case (4)
            r = s(idx)
        case (5)
            forall (i=1:4) r(i) = s(5-i)*s(1)
        case (6)
            associate (t => s)
                r = t(4:1:-1)
            end associate
        case (7)
            where (r > s(2)) s = r - s(1)
        end select
    end function

    function counts(n) result(r)
        integer, intent(in) :: n
        integer, allocatable :: r(:), s(:)
        allocate(r(n))
        r = 1
        return
    entry shifted_counts(n) result(s)
        allocate(s(n))
        s = 2
        r = r + s(1)
    end function
end module

program entry_result_storage_02
    use entry_result_storage_02_mod
    implicit none
    real :: y(3)
    type(t) :: z
    integer :: i
    real :: x(4), expected(4,7)
    x = [2.0, 3.0, 4.0, 5.0]
    expected = reshape([5.0, 7.0, 9.0, 11.0, &
        4.0, 2.0, 3.0, 4.0,  3.0, 4.0, 5.0, 2.0,  5.0, 4.0, 3.0, 2.0, &
        10.0, 8.0, 6.0, 4.0,  5.0, 4.0, 3.0, 2.0,  2.0, 3.0, 2.0, 3.0], [4, 7])
    do i = 1, 7
        if (any(abs(second(x, i) - expected(:,i)) > 1e-6)) then
            print *, i, second(x, i)
            error stop 5
        end if
    end do
    if (any(abs(first(x, 1) - x - 1) > 1e-6)) error stop 6
    if (any(shifted_counts(3) /= 4)) error stop 7
    if (any(counts(3) /= 1)) error stop 8
    y = f()
    if (any(abs(y - [3.0, 2.0, 1.0]) > 1e-6)) error stop 1
    y = g()
    if (any(abs(y - [3.0, 2.0, 1.0]) > 1e-6)) error stop 2
    z = ft()
    if (any(abs(z%w - [3.0, 2.0, 1.0]) > 1e-6)) error stop 3
    z = gt()
    if (any(abs(z%w - [3.0, 2.0, 1.0]) > 1e-6)) error stop 4
end program
