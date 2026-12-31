! Declarations that refer to a large (> 1 MB) array of a procedure that a DATA
! statement initializes: named constants, bounds and pointer initialization.
subroutine ext_inquiry(r)
    implicit none
    integer, intent(out) :: r(5)
    integer, parameter :: n = 400000
    integer :: a(0:n-1)
    integer, parameter :: sz = size(a), lb = lbound(a, 1), ub = ubound(a, 1)
    integer, parameter :: k = kind(a)
    integer :: w(size(a)/100000)
    data a /n*3/
    w = a(ub)
    r = [sz, lb, ub, k, sum(w)]
end subroutine

subroutine ext_pointer(r)
    implicit none
    integer, intent(out) :: r
    integer, parameter :: n = 400000
    integer, target, save :: a(n)
    integer, pointer :: p => a(7)
    data a /n*3/
    r = p + a(n)
    p = p + 1
end subroutine

subroutine ext_block(r)
    implicit none
    integer, intent(out) :: r
    block
        integer, parameter :: n = 400000
        integer :: b(n)
        integer, parameter :: m = size(b)
        data b /n*6/
        r = b(m)
        b(m) = b(m) + 1
    end block
end subroutine

program data_large_saved_05
    implicit none
    interface
        subroutine ext_inquiry(r)
            integer, intent(out) :: r(5)
        end subroutine
        subroutine ext_pointer(r)
            integer, intent(out) :: r
        end subroutine
        subroutine ext_block(r)
            integer, intent(out) :: r
        end subroutine
    end interface
    integer :: r(5), s

    call ext_inquiry(r)
    if (any(r /= [400000, 0, 399999, kind(1), 12])) error stop 1
    call ext_pointer(s)
    if (s /= 6) error stop 2
    call ext_pointer(s)
    if (s /= 7) error stop 3
    call ext_block(s)
    if (s /= 6) error stop 5
    call ext_block(s)
    if (s /= 7) error stop 6

    block
        integer, parameter :: n = 400000
        integer :: b(n)
        integer, parameter :: m = size(b)
        data b /n*4/
        if (b(m) /= 4) error stop 4
    end block
end program
