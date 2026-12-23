module read_implied_do_4_m
    ! READ of a character array through an implied DO with run-time bounds
    implicit none
    type :: box
        integer :: n
        character(4) :: t(5)
        character(4), allocatable :: a(:)
    end type
contains
    subroutine read_explicit(u, m, t)
        integer, intent(in) :: u, m
        character(*), intent(inout) :: t(0:m)
        integer :: i, n
        n = 0
        read(u) n, (t(i), i=1, n)
        if (n /= 3) error stop 101
    end subroutine

    subroutine read_assumed_size(u, t)
        integer, intent(in) :: u
        character(4), intent(inout) :: t(*)
        integer :: i, n
        n = 0
        read(u) n, (t(i), i=2, n+1)
    end subroutine

    subroutine read_assumed_shape(u, t)
        integer, intent(in) :: u
        character(*), intent(inout) :: t(0:)
        integer :: i, n
        n = 0
        read(u) n, (t(i), i=0, n-1)
    end subroutine

    subroutine read_allocatable(u, t)
        integer, intent(in) :: u
        character(:), allocatable, intent(inout) :: t(:)
        integer :: i, n
        n = 0
        read(u) n, (t(i), i=1, n)
    end subroutine
end module

program read_implied_do_4
    use read_implied_do_4_m
    implicit none
    character(4), parameter :: v(3) = ["aaaa", "bbbb", "cccc"]
    character(4), target :: t(5)
    character(4) :: z(0:4)
    character(4), allocatable :: a(:)
    character(:), allocatable :: d(:)
    character(4), pointer :: p(:)
    character(80) :: long(4)
    character(40) :: s
    type(box) :: b
    integer :: u, n, i, m, ios

    ! sequential unformatted: one record per statement
    open(newunit=u, status="scratch", form="unformatted")
    write(u) 3, v
    write(u) 77
    call check_file()

    ! the bound already has its value before the statement
    t = "-"
    rewind(u)
    n = 3
    read(u) n, (t(i), i=1, n)
    if (any(t /= [character(4) :: v, "-", "-"])) error stop 1

    ! dummy arguments
    z = "-"
    rewind(u)
    call read_explicit(u, 4, z)
    if (any(z /= [character(4) :: "-", v, "-"])) error stop 2
    t = "-"
    rewind(u)
    call read_assumed_size(u, t)
    if (any(t /= [character(4) :: "-", v, "-"])) error stop 3
    t = "-"
    rewind(u)
    call read_assumed_shape(u, t(2:5))
    if (any(t /= [character(4) :: "-", v, "-"])) error stop 4
    t = "-"
    rewind(u)
    call read_assumed_shape(u, t(1:5:2))
    if (any(t /= [character(4) :: v(1), "-", v(2), "-", v(3)])) error stop 5
    allocate(character(4) :: d(5))
    d = "-"
    rewind(u)
    call read_allocatable(u, d)
    if (any(d /= [character(4) :: v, "-", "-"])) error stop 6

    ! an array pointer, contiguous or not
    t = "-"
    p(-1:) => t
    rewind(u)
    n = 0
    read(u) n, (p(i), i=0, n-1)
    if (any(t /= [character(4) :: "-", v, "-"])) error stop 7
    t = "-"
    p => t(5:1:-2)
    rewind(u)
    n = 0
    read(u) n, (p(i), i=1, n)
    if (any(t /= [character(4) :: v(3), "-", v(2), "-", v(1)])) error stop 8

    ! array components, with a component as the bound
    b%t = "-"
    b%n = 0
    rewind(u)
    read(u) b%n, (b%t(i), i=1, b%n)
    if (any(b%t /= [character(4) :: v, "-", "-"])) error stop 9
    allocate(b%a(0:4))
    b%a = "-"
    b%n = 0
    rewind(u)
    read(u) b%n, (b%a(i), i=1, b%n)
    if (any(b%a /= [character(4) :: "-", v, "-"])) error stop 10
    read(u) m
    if (m /= 77) error stop 11

    ! the record is too short for the elements
    allocate(a(5))
    a = "-"
    rewind(u)
    n = 5
    read(u, iostat=ios) m, (a(i), i=1, n)
    if (ios == 0) error stop 12
    close(u)

    ! elements longer than a descriptor
    open(newunit=u, status="scratch", form="unformatted")
    long(1) = repeat("x", 80)
    long(2) = "second"
    write(u) 2, long(1:2)
    write(u) 7
    rewind(u)
    long = "-"
    n = 0
    read(u) n, (long(i), i=2, n+1)
    if (long(1) /= "-" .or. long(2) /= repeat("x", 80)) error stop 13
    if (long(3) /= "second" .or. long(4) /= "-") error stop 14
    read(u) m
    if (m /= 7) error stop 15
    close(u)

    ! unformatted stream
    open(newunit=u, status="scratch", form="unformatted", access="stream")
    write(u) 3, v
    write(u) 77
    call check_file()
    close(u)

    ! list-directed, external and internal
    open(newunit=u, status="scratch")
    write(u, "(a)") " 3 aaaa 'bbbb' cccc 9"
    write(u, "(a)") " 77"
    s = " 3 aaaa 'bbbb' cccc 9"
    do m = 0, 4, 4
        t = "-"
        z = "-"
        a = "-"
        rewind(u)
        n = m
        read(u, *) n, (t(i), i=1, n)
        read(u, *) i
        if (n /= 3 .or. i /= 77) error stop 16
        if (any(t /= [character(4) :: v, "-", "-"])) error stop 17
        rewind(u)
        n = m
        read(u, *) n, (a(i), i=2, n+1)
        if (any(a /= [character(4) :: "-", v, "-"])) error stop 18
        t = "-"
        a = "-"
        n = m
        read(s, *) n, (t(i), i=2, n+1)
        if (any(t /= [character(4) :: "-", v, "-"])) error stop 19
        n = m
        read(s, *) n, (z(i), i=1, n)
        if (any(z /= [character(4) :: "-", v, "-"])) error stop 20
        n = m
        read(s, *) n, (a(i), i=1, n)
        if (any(a /= [character(4) :: v, "-", "-"])) error stop 21
    end do
    close(u)
    print *, "ok"

contains

    ! The bound is stale before the statement: too small, then too large
    subroutine check_file()
        character(4) :: f(5), l(0:4)
        character(4), allocatable :: c(:)
        integer :: k, stale, nn, last
        allocate(c(5))
        do stale = 0, 1000, 1000
            f = "-"
            l = "-"
            c = "-"
            rewind(u)
            nn = stale
            read(u) nn, (f(k), k=1, nn)
            if (nn /= 3) error stop 30
            if (any(f /= [character(4) :: v, "-", "-"])) error stop 31
            read(u) last
            if (last /= 77) error stop 32
            rewind(u)
            nn = stale
            read(u) nn, (l(k), k=2, nn+1)
            if (any(l /= [character(4) :: "-", "-", v])) error stop 33
            read(u) last
            if (last /= 77) error stop 34
            rewind(u)
            nn = stale
            read(u) nn, (c(k), k=2, nn+1)
            if (any(c /= [character(4) :: "-", v, "-"])) error stop 35
            read(u) last
            if (last /= 77) error stop 36
        end do
    end subroutine
end program
