! Only the chosen arm of a conditional expression is evaluated, also if an
! argument in it, such as `(a)` or `a + 1`, is stored in a temporary first.
module parenthesized_argument_07_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    integer :: calls = 0
contains
    integer function twice(n)
        integer, intent(in) :: n
        twice = 2*n
    end function

    integer function total(a)
        integer, intent(in) :: a(:)
        calls = calls + 1
        total = sum(a)
    end function

    integer function length(s)
        character(*), intent(in) :: s
        calls = calls + 1
        length = len(s)
    end function

    integer function get_n(x)
        type(t), intent(in) :: x
        calls = calls + 1
        get_n = x%n
    end function

    logical function positive(a)
        integer, intent(in) :: a(:)
        calls = calls + 1
        positive = all(a > 0)
    end function

    subroutine check(actual, expected, code)
        integer, intent(in) :: actual, expected, code
        if (actual /= expected) then
            print *, code, actual, expected
            error stop
        end if
    end subroutine
end module

program parenthesized_argument_07
    use parenthesized_argument_07_mod
    implicit none
    integer, allocatable :: a(:), b(:)
    type(t), pointer :: p
    type(t), target :: q
    character(:), allocatable :: s
    integer :: i, k, n, c(3)

    p => null()
    allocate(b(3))
    b = [1, 2, 3]
    call check((allocated(a) ? total((a)) : -1), -1, 1)
    call check((allocated(a) ? total(a + 1) : -2), -2, 2)
    call check((associated(p) ? get_n((p)) : -3), -3, 3)
    call check((allocated(s) ? length((s)) : -4), -4, 4)
    call check(calls, 0, 5)
    call check((allocated(a) ? total((a)) : total((b))), 6, 6)
    call check((allocated(b) ? total(b + 1) : total((a))), 9, 7)
    call check((allocated(a) ? total((a)) : allocated(b) ? total((b)) : -1), 6, 8)
    call check((allocated(a) ? 1 : (size(b) > 5 ? total((b(6:8))) : 77)), 77, 9)
    call check(calls, 3, 10)

    q%n = 9
    p => q
    s = "hello"
    call check((associated(p) ? get_n((p)) : -3), 9, 11)
    call check((allocated(s) ? length((s)) : -4), 5, 12)
    call check(1 + (allocated(a) ? total((a)) : 4) * 2, 9, 13)

    i = 0
    do while ((i < 3 ? positive((b(i+1:))) : .false.))
        i = i + 1
    end do
    call check(i, 3, 14)

    n = 0
    do k = 1, 4
        if ((k <= 3 ? positive((b(k:3))) : .false.)) then
            n = n + 1
        else if ((k == 4 ? total((b)) == 6 : .false.)) then
            n = n + 10
        end if
    end do
    call check(n, 13, 15)

    ! An array operation in the chosen arm
    allocate(a(3))
    a = [1, 2, 3]
    call check((a(1) == 1 ? sum(a**2) : sum(a + 1)), 14, 16)
    call check((a(1) == 1 ? sum(a(1:2)**2) + total((a)) : 0), 11, 17)
    call check((size(a) == 4 ? 1 : (any(a /= a(1)) ? 2 : 3)), 2, 18)
    deallocate(a)

    ! The mask and the statements of a WHERE construct
    c = [1, 2, 3]
    where (c > (allocated(a) ? total((a)) : 1)) c = 5
    if (any(c /= [1, 5, 5])) error stop
    where (c > 1)
        b = 7
        c = (allocated(a) ? total((a)) : total((b)))
    end where
    if (any(c /= [1, 15, 15])) error stop

    ! A function reference that is a conditional argument
    b = [1, 2, 3]
    calls = 0
    call check(twice((allocated(a) ? total((a)) : 5)), 10, 19)
    call check(calls, 0, 20)
    call check(twice((allocated(a) ? 5 : total((b)))), 12, 21)
    call check(calls, 1, 22)

    ! The right operands of `.and.` and `.or.` are not evaluated either
    if (allocated(a) .and. positive((a))) error stop
    if (.not. (.not. allocated(a) .or. positive((a)))) error stop
    n = 0
    do while (n < 3 .and. positive((b(n+1:n+1))))
        n = n + 1
    end do
    call check(n, 3, 23)

    ! An inquiry does not evaluate its argument
    calls = 0
    if (kind(calls == 0 .and. positive((b))) /= kind(.true.)) error stop
    if (storage_size(calls == 0 .and. positive((b))) /= 32) error stop
    call check(calls, 0, 24)
    print *, "ok"
end program
