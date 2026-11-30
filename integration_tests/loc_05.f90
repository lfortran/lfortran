program loc_05
    implicit none

    type :: loc_05_pt
        integer :: id
        real(8) :: w
    end type

    integer :: v(10), g(3, 4)
    integer, allocatable :: av(:)
    integer, target :: t(10)
    integer, pointer :: pa(:)
    type(loc_05_pt) :: bs(4)
    integer(8) :: h, hs(3)

    v = 0
    g = 0
    t = 0
    allocate(av(6))
    av = 0
    bs%id = 0
    bs%w = 0

    ! a contiguous array section has the address of its first element
    h = loc(v(3:7))
    if (h /= loc(v(3))) error stop 1
    if (loc(v(:)) /= loc(v)) error stop 2
    if (loc(v(5:)) - loc(v) /= 16) error stop 3
    if (loc(g(:, 2)) - loc(g) /= 12) error stop 4
    if (loc(g(:, 3:4)) - loc(g) /= 24) error stop 5
    if (loc(av(2:)) - loc(av) /= 4) error stop 6
    pa => t(3:8)
    if (loc(pa(2:3)) - loc(t) /= 12) error stop 7
    call check_dummy(v, loc(v))

    ! a component of every element of an array is not contiguous: the
    ! address is not the same in every compiler, it only has to compile
    if (loc(bs%id) == 0) error stop 10
    if (loc(bs%w) == 0) error stop 11

    ! the array on the left side used inside loc on the right side
    hs = 0
    hs = loc(hs) - loc(hs(1)) + [1_8, 2_8, 3_8]
    if (any(hs /= [1_8, 2_8, 3_8])) error stop 12
    hs = loc(hs(2)) - loc(hs)
    if (any(hs /= 8)) error stop 13
    hs = loc(hs(2:3)) - loc(hs(1))
    if (any(hs /= 8)) error stop 14

    print *, "OK"
contains
    subroutine check_dummy(a, addr)
        integer, intent(in) :: a(:)
        integer(8), intent(in) :: addr
        if (loc(a(4:6)) - addr /= 12) error stop 21
        if (loc(a(:)) /= addr) error stop 22
    end subroutine
end program
