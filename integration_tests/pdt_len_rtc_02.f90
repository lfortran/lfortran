! Intrinsic assignment, argument association and array constructors with
! equal length type parameters pass their run-time checks (10.2.1.2,
! 15.5.2.5, 7.8). Allocating an allocated object with STAT= sets STAT= and
! leaves the object as it was (9.7.1.3, 9.7.4).
program pdt_len_rtc_02
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    type(vec(:)), allocatable :: z
    integer :: m, i, ist
    m = 2 + command_argument_count()
    block
        type(vec(m)) :: u, v, arr(3), c(2)
        u%a = 1
        v%a = 2
        do i = 1, 3
            arr(i)%a = i
        end do
        u = v
        if (any(u%a /= 2)) error stop "assign"
        if (total(m, arr) /= 2 + 4 + 6) error stop "total"
        c = [u, v]
        if (size(c) /= 2 .or. c(2)%n /= 2) error stop "constructor"
    end block
    allocate(vec(m) :: z)
    ist = 0
    allocate(vec(m + 1) :: z, stat=ist)
    if (ist == 0) error stop "allocated object not detected"
    if (z%n /= m) error stop "z%n"
    print *, "ok"
contains
    integer function total(k, x)
        integer, intent(in) :: k
        type(vec(k)), intent(in) :: x(:)
        integer :: j
        total = 0
        do j = 1, size(x)
            total = total + sum(x(j)%a)
        end do
    end function
end program
