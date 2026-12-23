module read_implied_do_5_m
    ! The variable of an implied DO in a READ is defined as by a DO loop
    implicit none
    integer :: im
contains
    subroutine read_dummy(u, x, k)
        integer, intent(in) :: u
        real(8), intent(inout) :: x(:)
        integer, intent(inout) :: k
        integer :: n
        read(u) n, (x(k), k=1, n)
    end subroutine
end module

program read_implied_do_5
    use read_implied_do_5_m
    implicit none
    integer :: u, n, i, a(5), z(0:4), y(2, 3)
    integer(8) :: i8
    integer(2) :: i2
    integer, allocatable :: c(:)
    integer, target :: t
    integer, pointer :: ip
    logical :: l(5)
    real(8) :: x(5)
    complex :: w(5)
    character(4) :: s(5)
    character(20) :: str

    open(newunit=u, status="scratch", form="unformatted")
    write(u) 3, 11, 22, 33
    write(u) 3, 1.5d0, 2.5d0, 3.5d0
    write(u) 2, .true., .true.
    write(u) 2, (1.0, 2.0), (3.0, 4.0)
    write(u) 2, "aaaa", "bbbb"
    write(u) 0, 99
    write(u) -5, 99
    write(u) 77
    rewind(u)
    allocate(c(5))
    i = -1; n = 0; a = 0
    read(u) n, (a(i), i=1, n)
    if (i /= 4) error stop 1
    if (any(a /= [11, 22, 33, 0, 0])) error stop 2
    i = -1; n = 0; x = 0
    call read_dummy(u, x, i)
    if (i /= 4) error stop 3
    if (any(x /= [1.5d0, 2.5d0, 3.5d0, 0d0, 0d0])) error stop 4
    i = -1; n = 0; l = .false.
    read(u) n, (l(i), i=2, n+1)
    if (i /= 4) error stop 5
    if (any(l .neqv. [.false., .true., .true., .false., .false.])) error stop 6
    i = -1; n = 0; w = 0
    read(u) n, (w(i), i=1, n)
    if (i /= 3) error stop 7
    if (w(2) /= (3.0, 4.0)) error stop 8
    i = -1; n = 0; s = "-"
    read(u) n, (s(i), i=1, n)
    if (i /= 3) error stop 9
    if (any(s /= [character(4) :: "aaaa", "bbbb", "-", "-", "-"])) error stop 10

    ! no iteration: the variable has the value of the lower bound
    i = -1; n = 4; a = 0
    read(u) n, (a(i), i=2, n)
    if (n /= 0 .or. i /= 2) error stop 11
    i = -1; n = 4; c = 0
    read(u) n, (c(i), i=1, n)
    if (n /= -5 .or. i /= 1) error stop 12
    if (any(a /= 0) .or. any(c /= 0)) error stop 13
    read(u) n
    if (n /= 77) error stop 14

    ! other kinds, a pointer, and module and host variables
    rewind(u)
    i8 = -1; a = 0
    read(u) n, (a(i8), i8=1, n)
    if (i8 /= 4) error stop 15
    rewind(u)
    i2 = -1; c = 0
    read(u) n, (c(i2), i2=2, n+1)
    if (i2 /= 5) error stop 16
    if (any(c /= [0, 11, 22, 33, 0])) error stop 17
    rewind(u)
    ip => t
    t = -1; a = 0
    read(u) n, (a(ip), ip=1, n)
    if (t /= 4) error stop 18
    if (any(a /= [11, 22, 33, 0, 0])) error stop 19
    rewind(u)
    im = -1; z = 0
    read(u) n, (z(im), im=1, n)
    if (im /= 4) error stop 20
    if (any(z /= [0, 11, 22, 33, 0])) error stop 21
    rewind(u)
    im = -1; y = 0
    read(u) n, (y(1, im), im=1, n)
    if (im /= 4) error stop 22
    if (any(y(1, :) /= [11, 22, 33])) error stop 23
    rewind(u)
    i = -1; im = -1
    call read_host()
    if (i /= 4 .or. im /= 4) error stop 24
    close(u)

    ! a later item and list-directed input use the value after the loop
    str = " 2 5 6 7"
    i = -1; a = 0
    read(str, *) n, (a(i), i=1, n), a(i)
    if (i /= 3) error stop 25
    if (any(a /= [5, 6, 7, 0, 0])) error stop 26
    open(newunit=u, status="scratch")
    write(u, "(a)") str, " 0", " 77"
    rewind(u)
    i = -1; a = 0
    read(u, *) n, (a(i), i=1, n), a(i)
    if (i /= 3) error stop 27
    if (any(a /= [5, 6, 7, 0, 0])) error stop 28
    i = -1; n = 5
    read(u, *) n, (a(i), i=1, n)
    if (i /= 1) error stop 29
    if (any(a /= [5, 6, 7, 0, 0])) error stop 30
    read(u, *) n
    if (n /= 77) error stop 31
    close(u)
    print *, "ok"

contains

    subroutine read_host()
        a = 0
        read(u) n, (a(i), i=1, n)
        rewind(u)
        a = 0
        read(u) n, (a(im), im=1, n)
        if (any(a /= [11, 22, 33, 0, 0])) error stop 40
    end subroutine
end program
