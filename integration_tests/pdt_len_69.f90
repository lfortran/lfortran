! SELECT TYPE on len-parameterized types: TYPE IS guards with all len
! parameters assumed, guards distinguished only by the kind parameter,
! CLASS IS (base(*)) matching an extension, CLASS DEFAULT, and type
! parameter inquiries through the associate name, which take the selector's
! run-time len values (11.1.11, C1165, C1168).
module pdt_len_69_m
    implicit none
    type :: base(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: v(n)
    end type
    type, extends(base) :: ext(m)
        integer, len :: m
        integer :: w(m)
    end type
    type :: box
        class(base(4, :)), allocatable :: c
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    integer function classify(x, n, m)
        class(base(4, *)), intent(in) :: x
        integer, intent(out) :: n, m
        n = -1
        m = -1
        select type (y => x)
        type is (base(4, *))
            classify = 1
            n = y%n
            if (size(y%v) /= y%n) error stop "size in type is base"
        type is (ext(k=4, n=*, m=*))
            classify = 2
            n = y%n
            m = y%m
            if (size(y%w) /= y%m) error stop "size in type is ext"
        class default
            classify = 3
            n = y%n
        end select
    end function
    integer function by_class(x)
        class(base(8, *)), intent(in) :: x
        select type (x)
        class is (ext(8, *, *))
            by_class = 10 * x%m + x%n
        class is (base(8, *))
            by_class = -x%n
        end select
    end function
    subroutine run(n, m)
        integer, intent(in) :: n, m
        type(base(4, n)) :: b4
        type(ext(4, n, m)) :: e4
        type(ext(8, n, m)) :: e8
        type(base(8, n)) :: b8
        integer :: nn, mm
        if (classify(b4, nn, mm) /= 1 .or. nn /= n) error stop "runtime base"
        if (classify(e4, nn, mm) /= 2 .or. nn /= n .or. mm /= m) error stop "runtime ext"
        if (by_class(e8) /= 10*m + n) error stop "runtime class is ext"
        if (by_class(b8) /= -n) error stop "runtime class is base"
    end subroutine
end module

program pdt_len_69
    use pdt_len_69_m
    implicit none
    type(base(4, 3)) :: b4
    type(ext(4, 2, 5)) :: e4
    type(ext(8, 1, 7)) :: e8
    class(base(4, :)), allocatable :: p
    type(box) :: bx
    integer :: n, m

    if (classify(b4, n, m) /= 1 .or. n /= 3) error stop "base"
    if (classify(e4, n, m) /= 2 .or. n /= 2 .or. m /= 5) error stop "ext"
    if (by_class(e8) /= 71) error stop "class is ext"
    allocate(ext(4, 6, 9) :: p)
    if (classify(p, n, m) /= 2 .or. n /= 6 .or. m /= 9) error stop "allocatable selector"
    select type (p)
    type is (base(4, *))
        error stop "wrong guard"
    class is (base(4, *))
        if (p%n /= 6) error stop "class is base"
    end select
    allocate(ext(4, rt(2), rt(3)) :: bx%c)
    select type (a => bx%c)
    type is (ext(4, *, *))
        if (a%n /= 2 .or. a%m /= 3 .or. size(a%w) /= 3) error stop "component selector"
        a%w = 8
    class default
        error stop "component selector type"
    end select
    select type (a => bx%c)
    type is (ext(4, *, *))
        if (any(a%w /= 8)) error stop "component defined through associate name"
    end select
    call run(rt(3), rt(4))
    call run(rt(1), rt(8))
    print *, "ok"
end program
