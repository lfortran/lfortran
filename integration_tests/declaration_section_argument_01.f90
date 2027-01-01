module declaration_section_argument_01_mod
    ! A function in a declaration gets an assumed-shape dummy argument. The
    ! actual argument is an array section with a stride.
    implicit none

contains

    pure integer function total(x)
        integer, intent(in) :: x(:)
        integer :: k
        total = 0
        do k = 1, size(x)
            total = total + x(k)
        end do
    end function

    pure integer function total2(x)
        integer, intent(in) :: x(:, :)
        integer :: k
        total2 = 0
        do k = 1, size(x, 2)
            total2 = total2 + total(x(:, k))
        end do
    end function

    function text(x) result(s)
        integer, intent(in) :: x(:)
        character(len=total(x)) :: s
        s = repeat("ab", len(s))
        s(len(s):) = "."
    end function

    function text_sum(x) result(s)
        integer, intent(in) :: x(:)
        character(len=sum(x)) :: s
        s = repeat("ab", len(s))
        s(len(s):) = "."
    end function

    function numbers(x) result(r)
        integer, intent(in) :: x(:)
        integer :: r(total(x))
        integer :: k
        do k = 1, size(r)
            r(k) = k
        end do
    end function

    subroutine locals(x, n)
        integer, intent(in) :: x(:)
        integer, intent(in) :: n
        integer :: a(total(x)), b(0:maxval(x), 2), d(total(x(2:)))
        character(len=total(x) + 1) :: s
        a = 1
        b = 2
        d = 4
        s = "x"
        if (size(d) /= n - x(1)) error stop
        if (size(a) /= n) error stop
        if (sum(a) /= n) error stop
        if (ubound(b, 1) /= maxval(x)) error stop
        if (len(s) /= n + 1) error stop
        block
            integer :: c(2*total(x))
            c = 3
            if (size(c) /= 2*n) error stop
        end block
    end subroutine

    subroutine rank2(x, n)
        integer, intent(in) :: x(:, :)
        integer, intent(in) :: n
        integer :: a(total2(x)), b(total(x(2, :)))
        a = 1
        b = 1
        if (sum(a) /= n) error stop
        if (size(b) /= sum(x(2, :))) error stop
    end subroutine

    subroutine contiguous_dummy(x, n)
        integer, intent(in), contiguous :: x(:)
        integer, intent(in) :: n
        integer :: a(total(x))
        a = 1
        if (sum(a) /= n) error stop
    end subroutine

end module

program declaration_section_argument_01
    use declaration_section_argument_01_mod
    implicit none
    integer :: a(3, 4), k
    integer, allocatable :: r(:)
    integer, target :: t(4) = [2, 1, 4, 1]
    integer, pointer :: q(:)

    a = 1
    a(2, :) = [2, 3, 4, 5]

    if (len(text(a(2, :))) /= 14) error stop
    if (text(a(2, :)) /= "abababababababab"(1:13) // ".") error stop
    if (text(a(:, 2)) /= "abab.") error stop
    if (text(a(2, 4:1:-3)) /= "ababab.") error stop
    if (text_sum(a(2, :)) /= "abababababababab"(1:13) // ".") error stop
    if (text_sum(a(2, 1:4:2)) /= "ababa.") error stop

    q => t(1:3:2)
    if (len(text(q)) /= 6) error stop
    if (text_sum(q) /= "ababa.") error stop

    allocate(r(14))
    r = numbers(a(2, :))
    if (any(r /= [(k, k = 1, 14)])) error stop

    call locals(a(2, :), 14)
    call locals(a(:, 1), 4)
    call locals(a(2, 4:1:-3), 7)
    call rank2(a(1:3:2, :), 8)
    call rank2(a(3:1:-1, 1:4:3), 11)
    call contiguous_dummy(a(2, :), 14)
    print *, "ok"
end program
