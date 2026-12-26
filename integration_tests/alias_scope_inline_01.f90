! The storage of a dummy argument in one call is that of another one, or of a
! component, in the next call. The calls are inlined into the loop, or a
! recursive call becomes a loop.
module alias_scope_inline_01_mod
    implicit none
    type :: field
        real(8), allocatable :: k(:)
    end type
    real(8), private :: total = 0
    private :: relax, relax_allocatable, relax_with, relax_callback, count_up
    abstract interface
        subroutine relax_interface(x, y, i, j, n)
            real(8), intent(inout) :: x(3), y(3)
            integer, value :: i, j, n
        end subroutine
    end interface
contains
    subroutine test_recursion(i, j)
        integer, intent(in) :: i, j
        real(8), allocatable :: x(:), y(:)
        real(8) :: a(4), b(4), w(4)
        allocate(x(4), y(4))
        x = 1; y = 2
        call relax(x, y, i, j, 5)
        if (abs(x(2) - 7.9375d0) > 1d-12 .or. abs(y(2) - 11.34375d0) > 1d-12) error stop
        x = 1; y = 2
        call relax_allocatable(x, y, i, j, 5)
        if (abs(x(2) - 7.9375d0) > 1d-12 .or. abs(y(2) - 11.34375d0) > 1d-12) error stop
        a = 1; b = 2
        call relax_with(relax_callback, a, b, i, j, 5)
        if (abs(a(2) - 7.9375d0) > 1d-12 .or. abs(b(2) - 11.34375d0) > 1d-12) error stop
        a = 1; b = 2; w = 3
        call count_up(a, b, w, i-1, 1)
        if (abs(total - 16) > 1d-12) error stop
    end subroutine

    subroutine step(new, old, i, j)
        real(8), allocatable, intent(inout) :: new(:)
        real(8), allocatable, intent(in) :: old(:)
        integer, intent(in) :: i, j
        new(i) = 2*old(j) - new(j) + 1
    end subroutine

    subroutine step_component(new, old, i, j)
        real(8), allocatable, intent(inout) :: new(:)
        type(field), intent(in) :: old
        integer, intent(in) :: i, j
        new(i) = 2*old%k(j) - new(j) + 1
    end subroutine

    subroutine drive(a, i, j, n)
        type(field), intent(inout) :: a(2)
        integer, intent(in) :: i, j, n
        integer :: l, c
        c = 1
        do l = 1, n
            call step(a(3-c)%k, a(c)%k, i, j)
            c = 3 - c
        end do
    end subroutine

    subroutine drive_component(a, i, j, n)
        type(field), intent(inout) :: a(2)
        integer, intent(in) :: i, j, n
        integer :: l, c
        c = 1
        do l = 1, n
            call step_component(a(3-c)%k, a(c), i, j)
            c = 3 - c
        end do
    end subroutine

    ! x is b%k in the calls that write it, and b%k is not referenced then
    subroutine write_or_read(x, b, i, j, write, r)
        real(8), allocatable, intent(inout) :: x(:)
        type(field), intent(in) :: b
        integer, intent(in) :: i, j
        logical, intent(in) :: write
        real(8), intent(inout) :: r
        if (write) then
            x(i) = x(i) + 1
        else
            r = 3*r + b%k(j)
        end if
    end subroutine

    subroutine alternate(b, i, j, n, r)
        type(field), intent(inout) :: b
        integer, intent(in) :: i, j, n
        real(8), intent(out) :: r
        integer :: l
        r = b%k(j)
        do l = 1, n
            call write_or_read(b%k, b, i, j, mod(l, 2) == 1, r)
        end do
    end subroutine

    ! x and y are exchanged in the next call
    recursive subroutine relax(x, y, i, j, n)
        real(8), intent(inout) :: x(:), y(:)
        integer, value :: i, j, n
        y(i) = 0.5d0*x(j) + y(j) + 1
        if (n > 1) call relax(y, x, i, j, n-1)
    end subroutine

    recursive subroutine relax_allocatable(x, y, i, j, n)
        real(8), allocatable, intent(inout) :: x(:), y(:)
        integer, value :: i, j, n
        y(i) = 0.5d0*x(j) + y(j) + 1
        if (n > 1) call relax_allocatable(y, x, i, j, n-1)
    end subroutine

    ! As relax, but the call is one of the dummy procedure
    recursive subroutine relax_with(p, x, y, i, j, n)
        procedure(relax_interface) :: p
        real(8), intent(inout) :: x(3), y(3)
        integer, value :: i, j, n
        y(i) = 0.5d0*x(j) + y(j) + 1
        if (n > 1) call p(y, x, i, j, n-1)
    end subroutine

    recursive subroutine relax_callback(x, y, i, j, n)
        real(8), intent(inout) :: x(3), y(3)
        integer, value :: i, j, n
        call relax_with(relax_callback, x, y, i, j, n)
    end subroutine

    ! The first element of y is read again as that of x in the next call
    recursive subroutine count_up(x, y, w, i, n)
        real(8), intent(in) :: x(:)
        real(8), intent(inout) :: y(:), w(:)
        integer, value :: i, n
        real(8) :: t
        total = 3*total + x(1)
        t = y(1)
        y(i) = t + 10
        if (n > 0) then
            call count_up(y, w, w, i, n-1)
            total = total + 1
        end if
    end subroutine
end module

program alias_scope_inline_01
    use alias_scope_inline_01_mod
    implicit none
    type(field) :: a(2)
    real(8) :: r
    allocate(a(1)%k(4), a(2)%k(4))

    a(1)%k = 1; a(2)%k = 2
    call drive(a, 2, 2, 7)
    if (any(abs(a(1)%k - [1, 16, 1, 1]) > 1d-12)) error stop
    if (any(abs(a(2)%k - [2, 22, 2, 2]) > 1d-12)) error stop

    a(1)%k = 1; a(2)%k = 2
    call drive_component(a, 2, 2, 7)
    if (any(abs(a(1)%k - [1, 16, 1, 1]) > 1d-12)) error stop
    if (any(abs(a(2)%k - [2, 22, 2, 2]) > 1d-12)) error stop

    a(1)%k = 1
    call alternate(a(1), 2, 2, 6, r)
    if (abs(r - 58) > 1d-12) error stop
    if (any(abs(a(1)%k - [1, 4, 1, 1]) > 1d-12)) error stop

    call test_recursion(2, 2)
    print *, "ok"
end program
