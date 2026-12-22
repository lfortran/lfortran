program block_39
    implicit none

    type :: inner_t
        integer :: m
    end type

    type :: t
        integer :: n
        type(inner_t) :: c
    end type

    type(t) :: x
    x%n = 4
    x%c%m = 3

    block
        real :: a(x%n)
        a = 1.0
        if (size(a) /= 4) error stop 1
        if (abs(sum(a) - 4.0) > 1e-6) error stop 2
    end block

    block
        real :: b(x%c%m)
        b = 2.0
        if (size(b) /= 3) error stop 3
        if (abs(sum(b) - 6.0) > 1e-6) error stop 4
    end block

    block
        integer :: d(x%n + 2)
        d = 5
        if (size(d) /= 6) error stop 5
        if (sum(d) /= 30) error stop 6
    end block

    block
        type(t) :: y
        y%n = 2
        block
            integer :: e(y%n)
            e = 7
            if (size(e) /= 2) error stop 7
            if (sum(e) /= 14) error stop 8
        end block
    end block

    print *, "ok"
end program block_39
