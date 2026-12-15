! SAME_TYPE_AS and EXTENDS_TYPE_OF ignore type parameters (both kind and
! len), and intrinsic assignment to a polymorphic class(base(:)) allocatable
! changes its dynamic type and len parameters to those of the expression
! (16.9.177, 16.9.86, 10.2.1.3).
module pdt_len_72_m
    implicit none
    type :: base(k, n)
        integer, kind :: k = 4
        integer, len :: n
        integer(k) :: a(n)
    end type
    type, extends(base) :: ext(m)
        integer, len :: m
        integer :: b(m)
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    subroutine run(n)
        integer, intent(in) :: n
        type(base(4, n)) :: x
        type(base(4, n + 1)) :: y
        type(ext(4, n, 2*n)) :: e
        class(base(4, :)), allocatable :: p
        if (.not. same_type_as(x, y)) error stop "same_type_as runtime lens"
        if (.not. extends_type_of(e, x)) error stop "extends_type_of runtime"
        x%a = 1
        e%a = 2
        e%b = 3
        p = x
        if (.not. same_type_as(p, x) .or. same_type_as(p, e)) error stop "p dynamic base"
        if (p%n /= n) error stop "p%n after base"
        p = e
        if (.not. same_type_as(p, e)) error stop "p dynamic ext"
        if (p%n /= n) error stop "p%n after ext"
        select type (p)
        type is (ext(4, *, *))
            if (p%m /= 2*n .or. any(p%b /= 3) .or. any(p%a /= 2)) error stop "p ext value"
        class default
            error stop "p not ext"
        end select
        p = y
        if (.not. same_type_as(p, y) .or. p%n /= n + 1) error stop "p back to base"
    end subroutine
end module

program pdt_len_72
    use pdt_len_72_m
    implicit none
    type(base(4, 3)) :: b43
    type(base(8, 3)) :: b83
    type(base(4, 5)) :: b45
    type(ext(8, 1, 2)) :: e812
    type(ext(4, 7, 7)) :: e477

    if (.not. same_type_as(b43, b83)) error stop "same_type_as ignores kind"
    if (.not. same_type_as(b43, b45)) error stop "same_type_as ignores len"
    if (same_type_as(b43, e477)) error stop "same_type_as base/ext"
    if (.not. extends_type_of(e812, b43)) error stop "extends_type_of ignores kind"
    if (.not. extends_type_of(e477, b45)) error stop "extends_type_of ignores len"
    if (extends_type_of(b43, e812)) error stop "base does not extend ext"
    if (.not. extends_type_of(e477, e812)) error stop "same type extends"
    call run(rt(2))
    call run(rt(4))
    print *, "ok"
end program
