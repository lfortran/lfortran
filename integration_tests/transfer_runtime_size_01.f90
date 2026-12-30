! TRANSFER with a SIZE that is not a constant: of a named constant, and in an
! expression, whose temporary takes the SIZE when the statement is executed.
! A function in SIZE is called once.
module transfer_runtime_size_01_mod
    implicit none
    integer, parameter :: c(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    integer :: calls = 0, packet = 0
contains
    subroutine check_named_constant()
        integer :: n, r(4), m(1)
        integer, allocatable :: a(:)
        real(8), parameter :: x(3) = [1, 2, 3]
        integer :: bits(6)
        n = 4
        r = transfer(c, m, n)
        if (any(r /= [1, 2, 3, 4])) error stop 1
        r(4:1:-1) = transfer(c, m, n)
        if (any(r /= [4, 3, 2, 1])) error stop 2
        allocate(a, source=transfer(c, m, n - 1))
        if (size(a) /= 3) error stop 3
        if (any(a /= [1, 2, 3])) error stop 4
        n = 6
        bits = transfer(x, m, n)
        if (any(transfer(bits, [0d0]) /= x)) error stop 5
        n = 3
        r(1:3) = 2*transfer(c, m, n) + 1
        if (any(r(1:3) /= [3, 5, 7])) error stop 6
    end subroutine

    subroutine check_expression(y, k)
        integer, intent(in) :: y(:, :), k
        integer :: i, j, n, r(12)
        character(4) :: text(3)
        real :: m(1)
        do i = 1, 3
            n = i*k
            r = -1
            r(1:n) = transfer(y, r, n) + 1
            if (any(r(1:n) /= [(j + 1, j=1, n)])) error stop 7
            if (any(r(n+1:) /= -1)) error stop 8
            if (sum(transfer(y, r, n)*2) /= n*(n + 1)) error stop 9
            if (any(transfer(real(y), m, n)/2 /= [(0.5*j, j=1, n)])) error stop 10
        end do
        n = 4
        where (transfer(y, r, n) > 2) r(1:n) = 0
        if (any(r(1:6) /= [2, 3, 0, 0, 6, 7])) error stop 11
        n = 3
        text = transfer("abcdefghi", ["abc"], n) // "."
        if (any(text /= ["abc.", "def.", "ghi."])) error stop 12
        if (any(twice(y, 5) /= [2, 4, 6, 8, 10])) error stop 13
    end subroutine

    ! 4 in the first call, 3 in each other one
    integer function next_size()
        calls = calls + 1
        next_size = 4
        if (calls > 1) next_size = 3
    end function

    subroutine set(v, y)
        integer, intent(inout) :: v(:)
        integer, intent(in) :: y(:, :)
        v = transfer(y, v, next_size())
    end subroutine

    subroutine check_calls(y)
        integer, intent(in) :: y(:, :)
        integer :: r(4), wide(8), i
        integer, allocatable :: a(:), b(:)
        calls = 0
        call set(r, y)
        if (any(r /= [1, 2, 3, 4]) .or. calls /= 1) error stop 14
        calls = 0
        wide = 0
        wide(1:7:2) = transfer(y, r, next_size())
        if (any(wide /= [1, 0, 2, 0, 3, 0, 4, 0]) .or. calls /= 1) error stop 15
        calls = 0
        allocate(a(4), source=transfer(y, r, next_size()))
        if (any(a /= [1, 2, 3, 4]) .or. calls /= 1) error stop 16
        calls = 0
        allocate(b, source=transfer(y, r, next_size()) + 1)
        if (size(b) /= 4 .or. calls /= 1) error stop 17
        if (any(b /= [2, 3, 4, 5])) error stop 18
        ! Once in each execution, only where the statement is executed
        calls = 0
        do i = 1, 3
            if (i /= 2) r(4:i:-1) = transfer(y, r, size_from(i))
        end do
        if (calls /= 2) error stop 19
        if (any(r /= [4, 3, 2, 1])) error stop 20
        calls = 0
        i = 0
        do while (sum(transfer(y, r, size_from(4 - i))) < 6)
            i = i + 1
        end do
        if (i /= 2 .or. calls /= 3) error stop 21
    end subroutine

    function read_packet() result(r)
        integer :: r(4)
        packet = 4
        r = [1, 2, 3, 4]
    end function

    integer function read_item()
        packet = 4
        read_item = 10
    end function

    integer function packet_length()
        packet_length = packet
    end function

    ! A function in the source is referenced before one in SIZE
    subroutine check_order(x)
        integer, intent(in) :: x(4)
        integer :: r(4)
        integer(1) :: bytes(4)
        packet = 2
        r = transfer(read_packet(), r, packet_length())
        if (any(r /= [1, 2, 3, 4])) error stop 26
        packet = 2
        r = transfer(x + read_item(), r, packet_length())
        if (any(r /= [11, 12, 13, 14])) error stop 27
        packet = 2
        r(4:1:-1) = transfer(read_packet(), r, packet_length())
        if (any(r /= [4, 3, 2, 1])) error stop 28
        packet = 2
        bytes = transfer(read_item(), bytes, packet_length())
        if (transfer(bytes, 0) /= 10) error stop 29
    end subroutine

    integer function size_from(i)
        integer, intent(in) :: i
        calls = calls + 1
        size_from = 5 - i
    end function

    ! The SIZE is a function that uses a variable of its host
    subroutine check_internal_function(y, n)
        integer, intent(in) :: y(:, :), n
        integer, allocatable :: a(:), b(:)
        integer, target :: t(6)
        integer, pointer :: p(:)
        allocate(a, source=transfer(y, [0], n_items()))
        if (size(a) /= 4) error stop 22
        if (any(a /= [1, 2, 3, 4])) error stop 23
        allocate(b(4), source=transfer(y, [0], n_items()))
        if (any(b /= a)) error stop 24
        t = 0
        p => t(5:2:-1)
        p = transfer(y, [0], n_items())
        if (any(t /= [0, 4, 3, 2, 1, 0])) error stop 25
    contains
        pure integer function n_items()
            n_items = n
        end function
    end subroutine

    pure function twice(y, k) result(r)
        integer, intent(in) :: y(:, :), k
        integer :: r(k), n
        n = k
        r = 2*transfer(y, r, n)
    end function
end module

program transfer_runtime_size_01
    use transfer_runtime_size_01_mod
    implicit none
    call check_named_constant()
    call check_expression(reshape([1, 2, 3, 4, 5, 6], [2, 3]), 2)
    call check_calls(reshape([1, 2, 3, 4, 5, 6], [2, 3]))
    call check_internal_function(reshape([1, 2, 3, 4, 5, 6], [2, 3]), 4)
    call check_order([1, 2, 3, 4])
    print *, "ok"
end program
