module loc_02_mod
    use iso_c_binding, only: c_double
    implicit none

    type, bind(c) :: loc_02_pair
        real(c_double) :: a
        real(c_double) :: b
    end type

    integer :: loc_02_modarr(5)
contains
    subroutine by_ref(d, addr)
        integer, intent(inout) :: d
        integer(8), intent(in) :: addr
        if (loc(d) /= addr) error stop 31
    end subroutine

    subroutine assumed_shape(a, addr)
        integer, intent(in) :: a(:)
        integer(8), intent(in) :: addr
        if (loc(a) /= addr) error stop 32
        if (loc(a(2)) /= addr + 4) error stop 33
    end subroutine

    subroutine explicit_shape(n, a, addr)
        integer, intent(in) :: n
        integer, intent(in) :: a(n)
        integer(8), intent(in) :: addr
        if (loc(a) /= addr) error stop 34
        if (loc(a(3)) /= addr + 8) error stop 35
    end subroutine

    subroutine assumed_size(a, addr)
        integer, intent(in) :: a(*)
        integer(8), intent(in) :: addr
        if (loc(a) /= addr) error stop 36
        if (loc(a(3)) /= addr + 8) error stop 37
    end subroutine

    subroutine alloc_dummy(a, addr)
        real(8), allocatable, intent(in) :: a(:)
        integer(8), intent(in) :: addr
        if (loc(a) /= addr) error stop 38
        if (loc(a(2)) /= addr + 8) error stop 39
    end subroutine

    subroutine char_dummy(s, addr)
        character(len=*), intent(in) :: s
        integer(8), intent(in) :: addr
        if (loc(s) /= addr) error stop 40
    end subroutine
end module

program loc_02
    use iso_c_binding, only: c_loc
    use loc_02_mod
    implicit none
    integer, target :: x, y
    integer :: vals(6), grid(2, 3)
    integer, target :: tv(4)
    real(8), allocatable :: ar(:)
    integer, pointer :: p, pa(:)
    type(loc_02_pair) :: pr, prs(3)
    character(len=5), target :: s
    character(len=3) :: sa(4)
    integer(8) :: gap, addrs(3)
    integer :: i

    x = 1
    y = 2
    vals = 7
    grid = 0
    tv = 0
    loc_02_modarr = 0
    allocate(ar(4))
    ar = 0
    pr = loc_02_pair(1.0d0, 2.0d0)
    prs = pr
    s = "hello"
    sa = "abc"

    ! a scalar
    if (loc(x) /= loc(x)) error stop 1
    if (loc(x) == loc(y)) error stop 2
    if (loc(x) /= transfer(c_loc(x), 0_8)) error stop 3

    ! an array and its elements
    gap = loc(vals(4)) - loc(vals(2))
    if (gap /= 8) error stop 4
    if (loc(vals) /= loc(vals(1))) error stop 5
    if (loc(grid(2, 2)) - loc(grid) /= 12) error stop 6
    if (loc(loc_02_modarr(3)) - loc(loc_02_modarr) /= 8) error stop 7
    do i = 1, 3
        addrs(i) = loc(vals(i))
    end do
    if (addrs(3) - addrs(1) /= 8) error stop 8

    ! an allocatable array
    if (loc(ar) /= loc(ar(1))) error stop 9
    if (loc(ar(3)) - loc(ar(1)) /= 16) error stop 10

    ! a pointer gives the address of its target
    p => x
    if (loc(p) /= loc(x)) error stop 11
    pa => tv
    if (loc(pa) /= loc(tv)) error stop 12
    if (loc(pa(2)) /= loc(tv(2))) error stop 13
    nullify(p)
    if (loc(p) /= 0) error stop 20

    ! derived type components
    if (loc(pr%b) - loc(pr%a) /= 8) error stop 14
    if (loc(pr) /= loc(pr%a)) error stop 15
    if (loc(prs(2)%a) - loc(prs(1)%a) /= 16) error stop 16
    if (loc(prs(2)) - loc(prs) /= 16) error stop 17

    ! character
    if (loc(s) /= transfer(c_loc(s), 0_8)) error stop 18
    if (loc(sa(2)) - loc(sa) /= 3) error stop 19

    ! a dummy argument has the address of the actual argument
    call by_ref(x, loc(x))
    call by_ref(vals(3), loc(vals(3)))
    call assumed_shape(vals, loc(vals))
    call explicit_shape(6, vals, loc(vals))
    call assumed_size(vals, loc(vals))
    call alloc_dummy(ar, loc(ar))
    call char_dummy(s, loc(s))

    print *, "OK"
end program
