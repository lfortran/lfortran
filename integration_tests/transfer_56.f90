module transfer_56_mod
    implicit none

    type :: int_arr_t
        integer :: a(2)
    end type

    type :: real_arr_t
        real(8) :: r(3)
    end type

    type :: mixed_t
        integer :: a(2)
        integer :: n
        real(8) :: r(2)
        real :: v(2, 3)
    end type

    type :: outer_t
        type(int_arr_t) :: inner
        integer :: c(2)
    end type

    type :: quad_t
        integer :: a, b, c, d
    end type

    type :: bytes_t
        integer(1) :: a, b, c, d
    end type

    type :: byte_arr_t
        integer(1) :: a(4)
    end type

    type :: leaf_t
        integer :: a
    end type

    type :: mid_t
        type(leaf_t) :: k
    end type

    type :: event_t
        integer :: t
        type(leaf_t) :: key
    end type

contains

    subroutine unpack_mixed(buf, m)
        integer(1), intent(in) :: buf(:)
        type(mixed_t), intent(out) :: m
        m = transfer(buf, m)
    end subroutine

    subroutine unpack_int_arr(n, buf, x)
        integer, intent(in) :: n
        integer, intent(in) :: buf(n)
        type(int_arr_t), intent(out) :: x
        x = transfer(buf, x)
    end subroutine

end module

program transfer_56
    use transfer_56_mod
    implicit none
    type(int_arr_t) :: x
    type(real_arr_t) :: y
    type(mixed_t) :: m, m2
    type(outer_t) :: o
    integer(1), allocatable :: bytes(:)
    integer :: i, j
    type(quad_t), allocatable :: qa
    type(quad_t), pointer :: qp
    type(quad_t), target :: qt
    type(quad_t) :: q
    type(int_arr_t), allocatable :: xa
    type(bytes_t) :: s
    type(byte_arr_t) :: ba
    character(2) :: ca(2)
    character(2), allocatable :: cal(:)
    character(len=:), allocatable :: cs
    type(mid_t) :: mid
    type(event_t) :: e

    x = transfer([1, 2], x)
    if (x%a(1) /= 1) error stop
    if (x%a(2) /= 2) error stop

    ! A source longer than the result
    x = transfer([3, 4, 5, 6], x)
    if (x%a(1) /= 3) error stop
    if (x%a(2) /= 4) error stop

    call unpack_int_arr(3, [8, 9, 10], x)
    if (x%a(1) /= 8) error stop
    if (x%a(2) /= 9) error stop

    ! A source shorter than the result: only the transferred part is defined
    x = transfer(7, x)
    if (x%a(1) /= 7) error stop

    y = transfer([1.5d0, 2.5d0, 3.5d0], y)
    if (abs(y%r(1) - 1.5d0) > 1d-12) error stop
    if (abs(y%r(2) - 2.5d0) > 1d-12) error stop
    if (abs(y%r(3) - 3.5d0) > 1d-12) error stop

    o = transfer([10, 20, 30, 40], o)
    if (o%inner%a(1) /= 10) error stop
    if (o%inner%a(2) /= 20) error stop
    if (o%c(1) /= 30) error stop
    if (o%c(2) /= 40) error stop

    ! Round trip through a byte buffer
    m%a = [11, 12]
    m%n = 13
    m%r = [14.25d0, 15.5d0]
    do j = 1, 3
        do i = 1, 2
            m%v(i, j) = real(10*i + j)
        end do
    end do
    allocate(bytes(storage_size(m)/8))
    bytes = transfer(m, bytes)
    call unpack_mixed(bytes, m2)
    if (any(m2%a /= [11, 12])) error stop
    if (m2%n /= 13) error stop
    if (abs(m2%r(1) - 14.25d0) > 1d-12) error stop
    if (abs(m2%r(2) - 15.5d0) > 1d-12) error stop
    do j = 1, 3
        do i = 1, 2
            if (abs(m2%v(i, j) - real(10*i + j)) > 1e-6) error stop
        end do
    end do

    m2 = transfer(bytes, m2)
    if (any(m2%a /= [11, 12])) error stop
    if (m2%n /= 13) error stop
    if (abs(m2%v(2, 3) - 23.0) > 1e-6) error stop

    ! Allocatable and pointer scalar sources
    allocate(qa)
    qa = quad_t(1, 2, 3, 4)
    q = transfer(qa, q)
    if (q%a /= 1 .or. q%b /= 2 .or. q%c /= 3 .or. q%d /= 4) error stop
    qt = quad_t(5, 6, 7, 8)
    qp => qt
    q = transfer(qp, q)
    if (q%a /= 5 .or. q%b /= 6 .or. q%c /= 7 .or. q%d /= 8) error stop
    allocate(xa)
    xa%a = [21, 22]
    x = transfer(xa, x)
    if (any(x%a /= [21, 22])) error stop

    ! Character array sources
    ca = ['ab', 'cd']
    s = transfer(ca, s)
    if (s%a /= ichar('a', 1) .or. s%b /= ichar('b', 1)) error stop
    if (s%c /= ichar('c', 1) .or. s%d /= ichar('d', 1)) error stop
    ba = transfer(ca, ba)
    if (any(ba%a /= [ichar('a', 1), ichar('b', 1), ichar('c', 1), ichar('d', 1)])) error stop
    allocate(cal(2))
    cal = ['ef', 'gh']
    ba = transfer(cal, ba)
    if (any(ba%a /= [ichar('e', 1), ichar('f', 1), ichar('g', 1), ichar('h', 1)])) error stop
    cs = 'wxyz'
    ba = transfer(cs, ba)
    if (any(ba%a /= [ichar('w', 1), ichar('x', 1), ichar('y', 1), ichar('z', 1)])) error stop

    ! Nested derived-type components (#18664)
    mid = transfer(5, mid)
    if (mid%k%a /= 5) error stop
    e%t = 3
    e%key%a = 9
    e%key = transfer(e, e%key)
    if (e%key%a /= 3) error stop
    print *, "ok"
end program
