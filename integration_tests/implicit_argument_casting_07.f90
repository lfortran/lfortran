! With an implicit interface, a numeric actual argument may be passed to a
! logical dummy argument and the other way round, as old codes do with parts
! of a real work array. The dummy argument is associated with the storage of
! the actual argument: nothing is converted or copied.
program implicit_argument_casting_07
    implicit none
    real(8) :: work(6)
    integer :: n, bits(2), one
    logical :: flags(3)
    logical(8) :: wide

    work = 1.5d0
    call mark(work(2), 4, 3)
    if (abs(work(1) - 1.5d0) > 1.0d-14) error stop 1
    if (abs(work(4) - 1.5d0) > 1.0d-14) error stop 2
    call count_true(work(2), 4, n)
    if (n /= 3) error stop 3

    call mark(one, 1, 2)
    call count_true(one, 1, n)
    if (n /= 1) error stop 4
    call mark(one, 1, 1)
    call count_true(one, 1, n)
    if (n /= 0) error stop 5

    call fill(flags, 3)
    call swap(flags, 1, 2)
    call check(flags, [20, 10, 30], 3)

    call choose(work(1), n)
    if (n /= 1) error stop 6
    call choose(0.0d0, n)
    if (n /= 0) error stop 7

    call set_wide(bits, .true._8)
    call get_wide(bits, wide)
    if (.not. wide) error stop 8
    call set_wide(bits, .false._8)
    call get_wide(bits, wide)
    if (wide) error stop 9
end program

subroutine mark(flag, n, skip)
    implicit none
    integer :: n, skip, i
    logical :: flag(n)
    do i = 1, n
        flag(i) = i /= skip
    end do
end subroutine

subroutine count_true(flag, n, total)
    implicit none
    integer :: n, total
    logical :: flag(*)
    total = count(flag(1:n))
end subroutine

subroutine fill(a, n)
    implicit none
    integer :: n, a(n), i
    a = [(10 * i, i = 1, n)]
end subroutine

subroutine swap(a, i, j)
    implicit none
    integer :: a(*), i, j, t
    t = a(i)
    a(i) = a(j)
    a(j) = t
end subroutine

subroutine check(a, b, n)
    implicit none
    integer :: n, a(n), b(n)
    if (any(a /= b)) error stop 10
end subroutine

! The dummy argument is not referenced
subroutine choose(unused, n)
    implicit none
    logical :: unused
    integer :: n
    integer, save :: calls = 0
    calls = calls + 1
    n = mod(calls, 2)
end subroutine

subroutine set_wide(flag, value)
    implicit none
    logical(8) :: flag, value
    flag = value
end subroutine

subroutine get_wide(flag, value)
    implicit none
    logical(8) :: flag, value
    value = flag
end subroutine
