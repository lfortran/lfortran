! Scoping of len PDTs: a type defined locally in a subroutine (with a
! run-time len object and a constant len object), and host association
! of a main-program PDT variable in internal procedures (8.3, 10.1.11,
! 19.5.1.4).
module pdt_len_08_m
    implicit none
    type :: buf(n)
        integer, len :: n
        integer :: a(n)
        integer :: count = 0
    end type
contains
    subroutine local_type(m)
        integer, intent(in) :: m
        type :: local(n)
            integer, len :: n
            real :: x(n)
            integer :: y(2*n)
        end type
        type(local(m)) :: v
        type(local(3)) :: w
        if (v%n /= m .or. size(v%x) /= m .or. size(v%y) /= 2*m) error stop "local v"
        if (w%n /= 3 .or. size(w%x) /= 3 .or. size(w%y) /= 6) error stop "local w"
        v%x = 1.0
        w%x = [1.0, 2.0, 3.0]
        v%y = 2
        if (sum(v%x) /= real(m)) error stop "sum(v%x)"
        if (sum(w%x) /= 6.0) error stop "sum(w%x)"
        if (sum(v%y) /= 4*m) error stop "sum(v%y)"
    end subroutine
end module

program pdt_len_08
    use pdt_len_08_m
    implicit none
    type(buf(5)) :: hosted

    if (hosted%count /= 0) error stop "default initialization of count"
    hosted%a = 0
    call fill()
    if (any(hosted%a /= [1, 2, 3, 4, 5])) error stop "hosted%a"
    if (hosted%count /= 5) error stop "hosted%count"
    if (hosted_sum() /= 15) error stop "hosted_sum"

    call local_type(4 + command_argument_count())
    call local_type(1)

    print *, "ok"
contains
    subroutine fill()
        integer :: j
        if (hosted%n /= 5) error stop "hosted%n in internal procedure"
        if (size(hosted%a) /= 5) error stop "size(hosted%a) in internal procedure"
        do j = 1, hosted%n
            hosted%a(j) = j
            hosted%count = hosted%count + 1
        end do
    end subroutine

    integer function hosted_sum()
        hosted_sum = sum(hosted%a)
    end function
end program
