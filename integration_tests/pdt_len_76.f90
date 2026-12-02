! ASSOCIATE with len-parameterized selectors: a function result whose len is
! computed from the argument (inquiry through the associate name, two calls
! with different lens), a component, and the array designators x(:)%a(3) and
! x%chr(2:2) across an array of objects, defined through the associate name
! so the elements change (11.1.3).
module pdt_len_76_m
    implicit none
    type :: item(n)
        integer, len :: n
        integer :: a(n)
        character(len=n) :: chr
    end type
    type :: outer(n)
        integer, len :: n
        type(item(n + 1)) :: in
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    function make(m) result(r)
        integer, intent(in) :: m
        type(item(m)) :: r
        integer :: i
        r%a = [(i, i = 1, m)]
        r%chr = repeat("k", m)
    end function
    subroutine run(n)
        integer, intent(in) :: n
        type(item(n)) :: xs(4)
        type(outer(n)) :: o
        integer :: i
        do i = 1, 4
            xs(i)%a = i
            xs(i)%chr = repeat("a", n)
        end do
        associate (col => xs(:)%a(n), ch => xs%chr(1:1))
            if (size(col) /= 4 .or. any(col /= [1, 2, 3, 4])) error stop "col runtime"
            col = col * 10
            ch = "Z"
        end associate
        if (xs(3)%a(n) /= 30 .or. xs(4)%chr(1:1) /= "Z") error stop "defined through name runtime"
        associate (c => o%in)
            if (c%n /= n + 1 .or. size(c%a) /= n + 1) error stop "component selector runtime"
            c%a = 5
        end associate
        if (any(o%in%a /= 5)) error stop "component defined runtime"
    end subroutine
end module

program pdt_len_76
    use pdt_len_76_m
    implicit none
    type(item(3)) :: x(3)
    integer :: i, m

    m = rt(4)
    associate (r => make(m))
        if (r%n /= m .or. size(r%a) /= m .or. len(r%chr) /= m) error stop "function selector"
        if (r%a(m) /= m) error stop "function selector value"
    end associate
    associate (r => make(m - 2), s => make(m + 1))
        if (r%n /= m - 2 .or. s%n /= m + 1) error stop "two function selectors"
    end associate

    do i = 1, 3
        x(i)%a = [i, 2*i, 3*i]
        x(i)%chr = "abc"
    end do
    associate (third => x(:)%a(3), mid => x%chr(2:2))
        if (any(third /= [3, 6, 9])) error stop "x(:)%a(3)"
        if (any(mid /= "b")) error stop "x%chr(2:2)"
        third = 0
        mid = "#"
    end associate
    if (any(x(:)%a(3) /= 0)) error stop "third defined"
    if (any(x%chr /= "a#c")) error stop "mid defined"
    call run(rt(2))
    call run(rt(6))
    print *, "ok"
end program
