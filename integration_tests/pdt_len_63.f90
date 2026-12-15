! A three-level extension chain where each level adds a len parameter and
! type-bound procedures; inherited bindings are invoked on extensions,
! overriding bindings dispatch dynamically, and every passed-object dummy
! has all len parameters assumed (7.5.5, 7.5.7.3, C765).
module pdt_len_63_m
    implicit none
    type :: lev1(a)
        integer, len :: a
        integer :: x(a)
    contains
        procedure :: total => total1
        procedure :: count1
    end type
    type, extends(lev1) :: lev2(b)
        integer, len :: b
        integer :: y(b)
    contains
        procedure :: total => total2
        procedure :: count2
    end type
    type, extends(lev2) :: lev3(c)
        integer, len :: c
        integer :: z(a + b + c)
    contains
        procedure :: total => total3
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    integer function total1(self)
        class(lev1(*)), intent(in) :: self
        total1 = sum(self%x)
    end function
    integer function count1(self)
        class(lev1(*)), intent(in) :: self
        count1 = self%a
    end function
    integer function total2(self)
        class(lev2(*, *)), intent(in) :: self
        total2 = self%lev1%total() + sum(self%y)
    end function
    integer function count2(self)
        class(lev2(*, *)), intent(in) :: self
        count2 = self%count1() + self%b
    end function
    integer function total3(self)
        class(lev3(*, *, *)), intent(in) :: self
        total3 = self%lev2%total() + sum(self%z)
    end function
    integer function via_base(o)
        class(lev1(*)), intent(in) :: o
        via_base = o%total()
    end function
    subroutine run(a, b, c)
        integer, intent(in) :: a, b, c
        type(lev3(a, b, c)) :: t
        t%x = 1
        t%y = 10
        t%z = 100
        if (size(t%z) /= a + b + c) error stop "size z"
        if (t%count1() /= a) error stop "inherited count1"
        if (t%count2() /= a + b) error stop "inherited count2"
        if (t%total() /= a + 10*b + 100*(a + b + c)) error stop "total3"
        if (via_base(t) /= t%total()) error stop "dynamic dispatch"
        if (via_base(t%lev2) /= a + 10*b) error stop "dispatch lev2"
        if (via_base(t%lev2%lev1) /= a) error stop "dispatch lev1"
    end subroutine
end module

program pdt_len_63
    use pdt_len_63_m
    implicit none
    type(lev3(1, 2, 3)) :: t
    type(lev2(2, 2)) :: u

    if (t%a /= 1 .or. t%b /= 2 .or. t%c /= 3) error stop "param order"
    t%x = 1
    t%y = 2
    t%z = 3
    if (t%total() /= 1 + 4 + 18) error stop "static total"
    u%x = 5
    u%y = 6
    if (u%total() /= 22 .or. u%count2() /= 4) error stop "lev2"
    call run(rt(2), rt(3), rt(4))
    call run(rt(1), rt(1), rt(1))
    print *, "ok"
end program
