! A scalar in parentheses passed to dummy arguments that are optional,
! polymorphic, of assumed rank, VALUE or of a BIND(C) procedure, and in calls
! that are evaluated conditionally or repeatedly
module parenthesized_argument_05_mod
    use iso_c_binding, only: c_ptr, c_int, c_loc, c_null_ptr, c_associated
    implicit none
    type :: list_t
        integer :: n = 4
        integer, allocatable :: a
    end type
    integer :: i = 1
    integer, allocatable :: a
    integer, pointer :: p
    integer, target :: t = 7
    type(c_ptr) :: c
    logical(1) :: l = .true.
    complex(8) :: z = (1, 2)
    type(list_t) :: list
contains
    subroutine define_all()
        i = -1
        a = -1
        p = -1
        c = c_null_ptr
        l = .false.
        z = 0
        list%n = -1
        list%a = -1
    end subroutine

    subroutine reset()
        i = 1
        a = 5
        t = 7
        p => t
        c = c_loc(t)
        l = .true.
        z = (1, 2)
        list%n = 4
        list%a = 6
    end subroutine

    subroutine check_optional(x, expected)
        integer, optional :: x
        integer, value :: expected
        call define_all()
        if (.not. present(x)) error stop 1
        if (x /= expected) error stop 2
        call reset()
    end subroutine

    subroutine check_polymorphic(x, expected)
        class(*) :: x
        integer, value :: expected
        call define_all()
        select type (x)
        type is (integer)
            if (x /= expected) error stop 3
        class default
            error stop 4
        end select
        call reset()
    end subroutine

    subroutine check_assumed_rank(x, expected)
        integer :: x(..)
        integer, value :: expected
        call define_all()
        select rank (x)
        rank (0)
            if (x /= expected) error stop 5
        rank default
            error stop 6
        end select
        call reset()
    end subroutine

    subroutine check_value(x, expected)
        integer, value :: x, expected
        call define_all()
        if (x /= expected) error stop 7
        call reset()
    end subroutine

    subroutine check_bind_c(x, expected) bind(c)
        integer(c_int) :: x
        integer(c_int), value :: expected
        call define_all()
        if (x /= expected) error stop 8
        call reset()
    end subroutine

    subroutine check_other_types(x, y, w)
        type(c_ptr) :: x
        logical(1) :: y
        complex(8) :: w
        call define_all()
        if (.not. c_associated(x)) error stop 9
        if (.not. y) error stop 10
        if (w /= (1, 2)) error stop 11
        call reset()
    end subroutine

    integer function same(x)
        integer :: x
        call define_all()
        same = x
        call reset()
    end function

    logical function next_is_below_3(x)
        integer :: x
        i = i + 1
        next_is_below_3 = x < 3
    end function

    logical function is_positive(x)
        integer :: x
        is_positive = x > 0
    end function

    recursive integer function factorial(n) result(r)
        integer :: n
        r = n
        if (n <= 1) return
        n = n - 1
        r = r * factorial((n))
    end function
end module

program parenthesized_argument_05
    use parenthesized_argument_05_mod
    implicit none
    integer :: k, n, b(3) = [1, 2, 3]

    call reset()
    call check_optional((i), 1)
    call check_optional((a), 5)
    call check_optional((p), 7)
    call check_optional((list%a), 6)
    call check_polymorphic((i), 1)
    call check_polymorphic((a), 5)
    call check_polymorphic((p), 7)
    call check_polymorphic((list%n), 4)
    call check_assumed_rank((i), 1)
    call check_assumed_rank((a), 5)
    call check_assumed_rank((p), 7)
    call check_assumed_rank((list%a), 6)
    call check_value((i), 1)
    call check_value((p), 7)
    call check_bind_c((i), 1)
    call check_bind_c((a), 5)
    call check_other_types((c), (l), (z))
    if (same((same((i)))) /= 1) error stop 12

    k = 4
    if (factorial((k)) /= 24) error stop 13
    if (k /= 4) error stop 14

    n = 0
    do while (next_is_below_3((i)))
        n = n + 1
    end do
    if (n /= 2) error stop 15

    n = 0
    do k = 1, 5
        if (k <= 3) then
            if (is_positive((b(k)))) n = n + 1
        end if
    end do
    if (n /= 3) error stop 16
    print *, "ok"
end program
