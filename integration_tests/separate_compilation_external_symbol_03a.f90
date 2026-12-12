module sep_comp_ext_sym_03_a
    implicit none
    type :: sep_comp_ext_sym_03_rng
        real :: x
    contains
        generic :: draw => draw_real
        procedure :: draw_real
        generic :: get => get_real
        procedure :: get_real
        generic :: operator(-) => neg_rng
        procedure :: neg_rng
        generic :: assignment(=) => assign_real
        procedure :: assign_real
    end type

    type, extends(sep_comp_ext_sym_03_rng) :: sep_comp_ext_sym_03_rng_ext
    end type

    type :: sep_comp_ext_sym_03_op
        integer :: n
    contains
        generic :: operator(-) => neg_n, sub_n
        procedure :: neg_n
        procedure :: sub_n
    end type
contains
    subroutine draw_real(self, r)
        class(sep_comp_ext_sym_03_rng), intent(inout) :: self
        real, intent(out) :: r
        r = self%x
    end subroutine

    real function get_real(self)
        class(sep_comp_ext_sym_03_rng), intent(in) :: self
        get_real = self%x
    end function

    type(sep_comp_ext_sym_03_rng) function neg_rng(self)
        class(sep_comp_ext_sym_03_rng), intent(in) :: self
        neg_rng%x = -self%x
    end function

    subroutine assign_real(self, v)
        class(sep_comp_ext_sym_03_rng), intent(inout) :: self
        real, intent(in) :: v
        self%x = v
    end subroutine

    pure integer function neg_n(self)
        class(sep_comp_ext_sym_03_op), intent(in) :: self
        neg_n = abs(self%n)
    end function

    pure integer function sub_n(a, b)
        class(sep_comp_ext_sym_03_op), intent(in) :: a
        type(sep_comp_ext_sym_03_op), intent(in) :: b
        sub_n = a%n - b%n
    end function
end module

module sep_comp_ext_sym_03_b
    use sep_comp_ext_sym_03_a
    implicit none
contains
    function make_arr(g, h) result(res)
        type(sep_comp_ext_sym_03_op), intent(in) :: g, h
        integer :: tmp(-g)
        integer :: res(g - h)
        tmp = 0
        res = 7 + size(tmp) - size(tmp)
    end function
end module

module sep_comp_ext_sym_03_rng
    implicit none
end module

module sep_comp_ext_sym_03_op
    implicit none
end module

module sep_comp_ext_sym_03_local_rng
    implicit none
end module

module sep_comp_ext_sym_03_c
    use sep_comp_ext_sym_03_rng
    use sep_comp_ext_sym_03_op
    use sep_comp_ext_sym_03_local_rng
    implicit none
end module

module sep_comp_ext_sym_03_d
    implicit none
contains
    subroutine run_all(r_sub, r_fn, r_neg, r_assign, r_ext)
        use sep_comp_ext_sym_03_a
        real, intent(out) :: r_sub, r_fn, r_neg, r_assign, r_ext
        type(sep_comp_ext_sym_03_rng) :: g, h
        class(sep_comp_ext_sym_03_rng), allocatable :: p
        type(sep_comp_ext_sym_03_rng_ext) :: ge

        g%x = 0.5
        call g%draw(r_sub)
        r_fn = g%get()
        h = -g
        r_neg = h%x

        allocate(sep_comp_ext_sym_03_rng :: p)
        p = 1.25
        r_assign = p%x

        ge%x = 2.5
        call ge%draw(r_ext)
    end subroutine

    subroutine run_op(s)
        use sep_comp_ext_sym_03_a
        use sep_comp_ext_sym_03_b
        integer, intent(out) :: s
        type(sep_comp_ext_sym_03_op) :: g, h

        g%n = 5
        h%n = 2
        s = sum(make_arr(g, h))
    end subroutine

    subroutine run_local(r1, r2, r3)
        use sep_comp_ext_sym_03_a
        real, intent(out) :: r1, r2, r3
        type, extends(sep_comp_ext_sym_03_rng) :: sep_comp_ext_sym_03_local_rng
        end type
        type(sep_comp_ext_sym_03_local_rng) :: g
        type(sep_comp_ext_sym_03_rng) :: h
        class(sep_comp_ext_sym_03_local_rng), allocatable :: p

        g%x = 0.5
        call g%draw(r1)
        h = -g
        r2 = h%x

        allocate(sep_comp_ext_sym_03_local_rng :: p)
        p = 1.25
        r3 = p%x
    end subroutine
end module
