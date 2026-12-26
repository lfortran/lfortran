! TRANSFER of an array of any rank with an array MOLD and without SIZE has a
! result of rank one with all elements of SOURCE in array element order.
module transfer_source_rank_01_mod
    implicit none
    type :: pair
        integer :: i
        real :: r
    end type
    type :: holder
        integer :: before = -1
        integer :: x(2, 3)
        integer :: after = -1
    end type
    type :: selection
        integer :: first = 1
    contains
        procedure :: get => get_selected
    end type
    integer :: calls = 0
    integer, target :: storage(8), square(2, 2)
contains
    subroutine check_assumed_shape(x, expected)
        integer, intent(in) :: x(:, :)
        integer, intent(in) :: expected(:)
        integer, allocatable :: r(:)
        integer :: m(1), i
        if (size(transfer(x, m)) /= size(expected)) error stop 1
        do i = 1, 2
            allocate(r(size(expected)))
            r = transfer(x, m)
            if (any(r /= expected)) error stop 2
            deallocate(r)
        end do
        allocate(r, source=transfer(x, m))
        if (size(r) /= size(expected)) error stop 3
        if (any(r /= expected)) error stop 4
        deallocate(r)
        allocate(r, source=transfer(x, m) + 1)
        if (size(r) /= size(expected)) error stop 31
        if (any(r /= expected + 1)) error stop 32
        if (any(transfer(x, m) /= expected)) error stop 5
        if (sum(2*transfer(x, m) + 1) /= 2*sum(expected) + size(expected)) error stop 6
        call check_argument(transfer(x, m), expected)
    end subroutine

    subroutine check_argument(a, expected)
        integer, intent(in) :: a(:), expected(:)
        if (size(a) /= size(expected)) error stop 7
        if (any(a /= expected)) error stop 8
    end subroutine

    pure function flat(x) result(r)
        integer, intent(in) :: x(:, :, :)
        integer :: r(size(x))
        r = transfer(x, r)
    end function

    function matrix(n) result(r)
        integer, intent(in) :: n
        integer :: r(2, n)
        integer :: i
        calls = calls + 1
        do i = 1, n
            r(:, i) = [2*i - 1, 2*i]
        end do
    end function

    subroutine check_ranks()
        integer :: x(6), a3(1, 2, 3), a4(2, 1, 3, 1), a7(1, 2, 1, 1, 3, 1, 1), i
        integer, parameter :: c(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
        integer, parameter :: from_constant(6) = transfer(c, [0])
        x = [(i, i = 1, 6)]
        a3 = reshape(x, shape(a3))
        a4 = reshape(x, shape(a4))
        a7 = reshape(x, shape(a7))
        if (any(flat(a3) /= x)) error stop 9
        if (any(transfer(a4, [0]) /= x)) error stop 10
        if (any(transfer(a7, [0]) /= x)) error stop 11
        if (any(transfer(c, [0]) /= x)) error stop 12
        if (any(from_constant /= x)) error stop 13
    end subroutine

    subroutine check_storage()
        integer, allocatable :: copy(:)
        integer, target :: big(4, 6)
        integer, pointer :: p(:, :)
        integer, allocatable :: a(:, :)
        type(holder) :: h, many(2, 3)
        integer :: i, j, r(6), spread_out(13), backwards(6)
        do j = 1, 6
            do i = 1, 4
                big(i, j) = 10*i + j
            end do
        end do
        call check_assumed_shape(big(1:2, 1:3), [11, 21, 12, 22, 13, 23])
        call check_assumed_shape(big(4:1:-2, 1:5:2), [41, 21, 43, 23, 45, 25])
        call check_assumed_shape(big(1:2, 3:2), [integer ::])
        p => big(4:1:-2, 1:5:2)
        r = transfer(p, r)
        if (any(r /= [41, 21, 43, 23, 45, 25])) error stop 14
        r = transfer(big(2:3, 2:4), r)
        if (any(r /= [22, 32, 23, 33, 24, 34])) error stop 15
        allocate(a(0:1, -1:1))
        a = matrix(3)
        r = transfer(a, r)
        if (any(r /= [1, 2, 3, 4, 5, 6])) error stop 16
        h%x = a
        r = transfer(h%x, r)
        if (any(r /= [1, 2, 3, 4, 5, 6])) error stop 17
        many%after = a
        r = transfer(many%after, r)
        if (any(r /= [1, 2, 3, 4, 5, 6])) error stop 18
        calls = 0
        r = transfer(matrix(3), r)
        if (any(r /= [1, 2, 3, 4, 5, 6]) .or. calls /= 1) error stop 19
        calls = 0
        allocate(copy, source=transfer(matrix(3), r))
        if (size(copy) /= 6 .or. calls /= 1) error stop 39
        if (any(copy /= [1, 2, 3, 4, 5, 6])) error stop 40
        r = transfer(a + 1, r)
        if (any(r /= [2, 3, 4, 5, 6, 7])) error stop 20
        ! targets that are not contiguous
        spread_out = 0
        spread_out(2:12:2) = transfer(a, r)
        if (any(spread_out(2:12:2) /= [1, 2, 3, 4, 5, 6])) error stop 21
        if (any(spread_out(1:13:2) /= 0)) error stop 22
        backwards(6:1:-1) = transfer(a, r)
        if (any(backwards /= [6, 5, 4, 3, 2, 1])) error stop 23
        spread_out = 0
        spread_out(2:12:2) = transfer(a, r, 6)
        if (any(spread_out(2:12:2) /= [1, 2, 3, 4, 5, 6])) error stop 35
        if (any(spread_out(1:13:2) /= 0)) error stop 36
        spread_out = 0
        spread_out(3:9:2) = transfer(real([1, 2], 8), r)
        if (any(transfer(spread_out(3:9:2), [0d0]) /= [1, 2])) error stop 37
        if (any(spread_out(2:12:2) /= 0) .or. any(spread_out(10:) /= 0)) error stop 38
    end subroutine

    subroutine check_types()
        real(8) :: d(2, 2)
        integer(8) :: bits(4)
        complex :: z(2, 2)
        logical :: l(2, 2)
        character(len=3) :: s(2, 2), t(4)
        type(pair) :: q(2, 2), qr(4)
        integer :: mold2(2, 2), i, j
        integer, allocatable :: halves(:)
        real :: x(2, 2)
        do j = 1, 2
            do i = 1, 2
                d(i, j) = i + 10*j
                z(i, j) = cmplx(i, j)
                s(i, j) = achar(64 + i) // achar(96 + j) // "."
                q(i, j) = pair(i, j)
            end do
        end do
        l = reshape([.true., .false., .false., .true.], [2, 2])
        x = real(d)
        bits = transfer(d, bits)
        do i = 1, 4
            if (abs(transfer(bits(i), 0d0) - d(mod(i - 1, 2) + 1, (i + 1)/2)) > 0) error stop 24
        end do
        if (any(transfer(z, [(0.0, 0.0)]) /= [(1, 1), (2, 1), (1, 2), (2, 2)])) error stop 25
        if (any(transfer(l, [.true.]) .neqv. [.true., .false., .false., .true.])) error stop 26
        t = transfer(s, t)
        if (any(t /= ["Aa.", "Ba.", "Ab.", "Bb."])) error stop 27
        qr = transfer(q, qr)
        if (any(qr%i /= [1, 2, 1, 2]) .or. any(qr%r /= [1, 1, 2, 2])) error stop 28
        ! Elements of another size
        allocate(halves, source=transfer(d, [0]))
        if (size(halves) /= 8) error stop 33
        if (any(transfer(halves, [0d0]) /= [11, 12, 21, 22])) error stop 34
        ! A mold of rank two
        if (size(transfer(x, mold2)) /= 4) error stop 29
        if (any(transfer(transfer(x, mold2), [0.0]) /= [11, 12, 21, 22])) error stop 30
    end subroutine

    function every_second() result(p)
        integer, pointer :: p(:)
        p => storage(1:8:2)
    end function

    function reversed() result(p)
        integer, pointer :: p(:, :)
        p => square(2:1:-1, :)
    end function

    function get_selected(self) result(p)
        class(selection), intent(in) :: self
        integer, pointer :: p(:)
        p => storage(self%first:8:3)
    end function

    ! The target of a pointer function result need not be contiguous
    subroutine check_pointer_results()
        integer, allocatable :: a(:), b(:), c(:)
        integer :: m(1), i
        character(40) :: line
        type(selection) :: s
        storage = [(i, i=1, 8)]
        square = reshape([1, 2, 3, 4], [2, 2])
        allocate(a, source=transfer(every_second(), m, 4))
        if (any(a /= [1, 3, 5, 7])) error stop 41
        write(line, '(4i3)') transfer(every_second(), m, 4)
        if (line /= "  1  3  5  7") error stop 42
        if (sum(transfer(every_second(), m, 3)) /= 9) error stop 43
        allocate(b, source=transfer(reversed(), m))
        if (size(b) /= 4) error stop 44
        if (any(b /= [2, 1, 4, 3])) error stop 45
        s%first = 2
        allocate(c, source=transfer(s%get(), m, 3))
        if (any(c /= [2, 5, 8])) error stop 46
    end subroutine
end module

program transfer_source_rank_01
    use transfer_source_rank_01_mod
    implicit none
    call check_ranks()
    call check_storage()
    call check_types()
    call check_pointer_results()
    print *, "ok"
end program
