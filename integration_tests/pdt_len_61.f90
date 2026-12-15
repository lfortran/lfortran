! Type extension with length type parameters: an extension that adds a len
! parameter and a component sized by inherited and new lens, positional
! parameter order parent-first, the parent component, an extension adding no
! parameters inheriting the list, and run-time lens (7.5.3.2, 7.5.7.2).
module pdt_len_61_m
    implicit none
    type :: base(n)
        integer, len :: n
        real :: a(n)
    end type
    type, extends(base) :: ext(m)
        integer, len :: m
        real :: b(n, m)
        character(len=n+m) :: s
    end type
    type, extends(base) :: same
        integer :: tag = 7
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    real function sum_base(x)
        type(base(*)), intent(in) :: x
        sum_base = sum(x%a)
    end function
    subroutine check_ext(x, n, m)
        type(ext(*, *)), intent(in) :: x
        integer, intent(in) :: n, m
        if (x%n /= n .or. x%m /= m) error stop "check_ext params"
        if (any(shape(x%b) /= [n, m])) error stop "check_ext shape"
        if (len(x%s) /= n + m) error stop "check_ext len"
        if (x%base%n /= n) error stop "check_ext parent"
    end subroutine
    subroutine run(n, m)
        integer, intent(in) :: n, m
        type(ext(n, m)) :: e
        type(ext(m=m, n=n)) :: f
        type(same(n=n)) :: s
        integer :: i
        call check_ext(e, n, m)
        call check_ext(f, n, m)
        do i = 1, n
            e%a(i) = i
        end do
        e%b = 1.0
        e%s = repeat("z", n + m)
        if (sum_base(e%base) /= n*(n + 1)/2.0) error stop "parent component actual"
        if (size(e%base%a) /= n) error stop "size parent a"
        f = e
        if (any(f%b /= 1.0) .or. f%s /= e%s) error stop "assign ext"
        if (s%n /= n .or. size(s%a) /= n .or. s%tag /= 7) error stop "same"
        if (s%base%n /= n) error stop "same parent"
    end subroutine
end module

program pdt_len_61
    use pdt_len_61_m
    implicit none
    type(ext(2, 3)) :: x
    type(ext(n=4, m=1)) :: y
    type(same(5)) :: z

    if (x%n /= 2 .or. x%m /= 3) error stop "positional order"
    if (any(shape(x%b) /= [2, 3])) error stop "shape x%b"
    if (len(x%s) /= 5) error stop "len x%s"
    if (y%n /= 4 .or. y%m /= 1) error stop "keyword order"
    if (size(y%a) /= 4) error stop "size y%a"
    if (z%n /= 5 .or. size(z%a) /= 5) error stop "inherited list"
    if (x%base%n /= 2) error stop "parent inquiry"
    call check_ext(x, 2, 3)
    call check_ext(y, 4, 1)
    call run(rt(3), rt(4))
    call run(rt(1), rt(2))
    print *, "ok"
end program
