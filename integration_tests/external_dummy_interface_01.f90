! An interface body for a dummy procedure that EXTERNAL already names
module external_dummy_interface_01_mod
implicit none
contains

    subroutine apply(cb, n, total)
        external :: cb
        interface
            subroutine cb(k, acc)
                integer, intent(in) :: k
                integer, intent(inout) :: acc
            end subroutine
        end interface
        integer, intent(in) :: n
        integer, intent(out) :: total
        integer :: i
        total = 0
        do i = 1, n
            call cb(k=i, acc=total)
        end do
    end subroutine

    real(8) function evaluate(f, x) result(r)
        interface
            real(8) function f(x)
                real(8), intent(in) :: x
            end function
        end interface
        external f
        real(8), intent(in) :: x
        r = f(x) + 1
    end function

    function mapped(f, v) result(w)
        external f
        interface
            function f(x) result(y)
                integer, intent(in) :: x(:)
                integer :: y(size(x))
            end function
        end interface
        integer, intent(in) :: v(:)
        integer :: w(size(v))
        w = f(v(size(v):1:-1))
    end function

    integer function maybe(f, k) result(r)
        optional :: f
        external f
        interface
            integer function f(k)
                integer, intent(in) :: k
            end function
        end interface
        integer, intent(in) :: k
        r = -1
        if (present(f)) r = f(k)
    end function

    ! Several optional dummies in one interface block
    integer function pick(f, g, s, k) result(r)
        optional :: f, g, s
        external :: f, g, s
        interface
            integer function f(k)
                integer, intent(in) :: k
            end function
            integer function g(k, m)
                integer, intent(in) :: k, m
            end function
            subroutine s(k)
                integer, intent(inout), optional :: k
            end subroutine
        end interface
        integer, intent(in) :: k
        r = 0
        if (present(f)) r = r + f(k)
        if (present(g)) r = r + 100*g(m=k, k=1)
        if (present(s)) call s(r)
    end function

    ! Two dummies of the same statement, one without an interface body
    subroutine both(p, q, k)
        external :: p, q
        interface
            subroutine q(k)
                integer, intent(inout), optional :: k
            end subroutine
        end interface
        integer, intent(inout) :: k
        call p(k)
        call q()
        call q(k)
    end subroutine

    subroutine add_square(k, acc)
        integer, intent(in) :: k
        integer, intent(inout) :: acc
        acc = acc + k*k
    end subroutine

    real(8) function halve(x)
        real(8), intent(in) :: x
        halve = x/2
    end function

    function triple(x) result(y)
        integer, intent(in) :: x(:)
        integer :: y(size(x))
        y = 3*x
    end function

    integer function next(k)
        integer, intent(in) :: k
        next = k + 1
    end function

    integer function distance(k, m)
        integer, intent(in) :: k, m
        distance = m - k
    end function

    subroutine twice(k)
        integer, intent(inout), optional :: k
        if (present(k)) k = 2*k
    end subroutine

end module

subroutine external_dummy_interface_01_inc(k)
    implicit none
    integer, intent(inout) :: k
    k = k + 1
end subroutine

program external_dummy_interface_01
    use external_dummy_interface_01_mod
    implicit none
    external :: external_dummy_interface_01_inc
    integer :: n
    call apply(add_square, 4, n)
    if (n /= 30) error stop 1
    if (abs(evaluate(halve, 5.0d0) - 3.5d0) > 1.0d-12) error stop 2
    if (any(mapped(triple, [1, 2, 3]) /= [9, 6, 3])) error stop 3
    if (maybe(next, 4) /= 5) error stop 4
    if (maybe(k=4) /= -1) error stop 5
    n = 4
    call both(external_dummy_interface_01_inc, twice, n)
    if (n /= 10) error stop 6
    if (pick(next, distance, twice, 4) /= 610) error stop 7
    if (pick(k=4) /= 0) error stop 8
    if (pick(g=distance, k=4) /= 300) error stop 9
    if (inner(next, 2) /= 3) error stop 10
    if (inner(k=2) /= -1) error stop 11
    print *, "ok"
contains
    integer function inner(f, k) result(r)
        optional :: f
        external :: f
        interface
            integer function f(k)
                integer, intent(in) :: k
            end function
        end interface
        integer, intent(in) :: k
        r = -1
        if (present(f)) r = f(k)
    end function
end program
