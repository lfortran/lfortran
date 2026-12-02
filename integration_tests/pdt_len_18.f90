! Automatic objects of len PDT type: the len value is established on
! entry to the procedure (or BLOCK) and is not affected by a later
! redefinition of the variables in the specification expression; BLOCKs
! inside a loop get a new len each iteration; a pure specification
! function in the type-param-value; automatic arrays sized by an
! inquiry of an automatic PDT object (8.3, 10.1.11, 11.1.4).
module pdt_len_18_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
        character(len=n) :: s
    end type
contains
    pure integer function npts(m)
        integer, intent(in) :: m
        npts = 2*m + 1
    end function

    subroutine fixed_on_entry(m)
        integer, intent(inout) :: m
        type(t(n=m)) :: a(2)
        type(t(m + 1)) :: b
        integer :: work(a(1)%n + b%n)
        integer :: m0
        m0 = m
        m = m + 10
        if (a(1)%n /= m0 .or. a(2)%n /= m0) error stop "a%n changed after redefinition of m"
        if (size(a(2)%a) /= m0) error stop "size(a(2)%a)"
        if (b%n /= m0 + 1 .or. len(b%s) /= m0 + 1) error stop "b"
        if (size(work) /= 2*m0 + 1) error stop "size(work)"
    end subroutine

    subroutine spec_function(m)
        integer, intent(in) :: m
        type(t(n=npts(m))) :: x
        if (x%n /= 2*m + 1 .or. size(x%a) /= 2*m + 1) error stop "spec function"
        x%a = 1.0
        if (sum(x%a) /= real(2*m + 1)) error stop "sum(x%a)"
    end subroutine
end module

program pdt_len_18
    use pdt_len_18_m
    implicit none
    integer :: k, m, total

    m = 3 + command_argument_count()
    call fixed_on_entry(m)
    if (m /= 13 + command_argument_count()) error stop "m modified by callee"

    call spec_function(1)
    call spec_function(4)

    total = 0
    do k = 1, 4
        block
            type(t(k)) :: v
            type(t(2*k)) :: w(k)
            if (v%n /= k .or. size(v%a) /= k .or. len(v%s) /= k) error stop "block v"
            if (size(w) /= k .or. w(k)%n /= 2*k) error stop "block w"
            v%a = 1.0
            w(1)%a = 2.0
            total = total + int(sum(v%a) + sum(w(1)%a))
        end block
    end do
    if (total /= (1 + 2 + 3 + 4) + 2*(2 + 4 + 6 + 8)) error stop "total"

    print *, "ok"
end program
