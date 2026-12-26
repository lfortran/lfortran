! An actual argument in parentheses is an expression: its dummy argument
! keeps its value when the variable is defined during the call.
module parenthesized_argument_01_mod
    implicit none
    type :: list_t
        integer :: n = 0
        real :: x(2) = 0
    end type
    type :: counter_t
        integer :: k = 0
    contains
        procedure :: check => counter_check
    end type
    interface check
        module procedure check_integer, check_real
    end interface
    integer :: n = 1, a(4) = [1, 2, 3, 4]
    real(8) :: d = 1.5d0
    complex :: c = (1.0, 2.0)
    logical :: l = .true.
    character(3) :: words(2) = ["one", "two"]
    integer, allocatable :: b(:)
    integer, pointer :: p => null()
    type(list_t) :: list
contains
    subroutine define_all()
        n = -1
        a = -1
        d = -1
        c = -1
        l = .false.
        words = "---"
        if (allocated(b)) b = -1
        if (associated(p)) p = -1
        list%n = -1
        list%x = -1
    end subroutine

    subroutine reset()
        n = 1
        a = [1, 2, 3, 4]
        d = 1.5d0
        c = (1.0, 2.0)
        l = .true.
        words = ["one", "two"]
        b(:) = [5, 6, 7]
        p = 8
        list%n = 2
        list%x = [9, 10]
    end subroutine

    subroutine check_integer(x, expected)
        integer :: x, expected
        call define_all()
        if (x /= expected) error stop 1
        call reset()
    end subroutine

    subroutine check_real(x, expected)
        real, intent(in) :: x, expected
        call define_all()
        if (x /= expected) error stop 2
        call reset()
    end subroutine

    subroutine check_others(x, y, z)
        real(8), intent(in) :: x
        complex, intent(in) :: y
        logical, intent(in) :: z
        call define_all()
        if (x /= 1.5d0 .or. y /= (1.0, 2.0) .or. .not. z) error stop 3
        call reset()
    end subroutine

    subroutine check_array(x, expected)
        integer, intent(in) :: x(:), expected(:)
        call define_all()
        if (lbound(x, 1) /= 1 .or. size(x) /= size(expected)) error stop 4
        if (any(x /= expected)) error stop 5
        call reset()
    end subroutine

    subroutine check_explicit(x, m, expected)
        integer :: m, x(m), expected(m)
        call define_all()
        if (any(x /= expected)) error stop 6
        call reset()
    end subroutine

    subroutine check_words(x)
        character(*), intent(in) :: x(:)
        call define_all()
        if (x(1) /= "one" .or. x(2) /= "two") error stop 7
        call reset()
    end subroutine

    subroutine check_list(x, m)
        type(list_t), intent(in) :: x
        integer, intent(in), optional :: m
        call define_all()
        if (x%n /= 2 .or. any(x%x /= [9, 10])) error stop 8
        if (.not. present(m)) error stop 9
        if (m /= 1) error stop 10
        call reset()
    end subroutine

    subroutine counter_check(self, x, expected)
        class(counter_t), intent(inout) :: self
        integer, intent(in) :: x, expected
        self%k = -1
        call define_all()
        if (x /= expected) error stop 12
        call reset()
    end subroutine

    logical function is_one(x)
        integer, intent(in) :: x
        call define_all()
        is_one = x == 1
        call reset()
    end function

    logical function below(x, limit)
        integer :: x, limit
        below = x < limit
        x = x + 1
    end function

    ! assigns y before it uses x
    subroutine double(y, x)
        integer, intent(out) :: y(:)
        integer, intent(in) :: x(:)
        integer :: i
        do i = 1, size(y)
            y(i) = 2*x(size(x) + 1 - i)
        end do
    end subroutine
end module

program parenthesized_argument_01
    use parenthesized_argument_01_mod
    implicit none
    type(counter_t) :: counter
    integer :: common_value, i, k
    common /parenthesized_argument_01_block/ common_value
    procedure(check_integer), pointer :: proc
    allocate(b(5:7), p)
    call reset()

    call check((n), 1)
    call check(((n)), 1)
    call check((a(3)), 3)
    call check((b(6)), 6)
    call check((p), 8)
    call check((list%n), 2)
    call check((list%x(2)), 10.0)
    call check_others((d), (c), (l))
    call check_array((a), [1, 2, 3, 4])
    call check_array((a(4:2:-1)), [4, 3, 2])
    call check_array((b), [5, 6, 7])
    call check_explicit((a), 4, [1, 2, 3, 4])
    call check_words((words))
    do i = 1, 3
        call check_list((list), m=(n))
    end do
    call counter%check((counter%k), 0)
    if (.not. is_one((n))) error stop 13
    proc => check_integer
    call proc((n), 1)

    k = 5
    call local((k))
    if (k /= 6) error stop 14
    common_value = 7
    call in_common((common_value))

    call double(a, (a))
    if (any(a /= [8, 6, 4, 2])) error stop 15

    ! the value is taken again in every iteration
    k = 0
    do while (below((k), 3))
        k = k + 1
        if (k > 3) error stop 16
    end do
    if (k /= 3) error stop 17
    ! nothing outside the array is read
    i = 5
    if (i <= 4 .and. below((a(min(i, 4))), 100)) error stop 18

    ! the shape of the result depends on the argument
    a = [1, 2, 3, 4]
    if (any(twice((a(2:3))) + twice((a(1:2))) /= [6, 10])) error stop 21

    print *, "ok"
    deallocate(p)
contains
    function twice(x) result(y)
        integer, intent(in) :: x(:)
        integer :: y(size(x))
        a = 0
        y = 2 * x
        a = [1, 2, 3, 4]
    end function

    subroutine local(x)
        integer :: x
        k = 6
        if (x /= 5) error stop 19
        x = 0
    end subroutine

    subroutine in_common(x)
        integer, intent(in) :: x
        integer :: v
        common /parenthesized_argument_01_block/ v
        v = 0
        if (x /= 7) error stop 20
    end subroutine
end program
