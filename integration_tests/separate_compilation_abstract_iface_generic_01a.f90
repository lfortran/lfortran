module separate_compilation_abstract_iface_generic_01_a
    implicit none
    type :: t
        integer :: x = 0
    end type t
    interface g
        module procedure g0
    end interface g
    interface t
        module procedure make_t
    end interface t
    interface operator(.addt.)
        module procedure add_t
    end interface operator(.addt.)
contains
    subroutine g0(val)
        integer, intent(inout) :: val
        val = val + 1
    end subroutine g0

    function make_t(x) result(res)
        integer, intent(in) :: x
        type(t) :: res
        res%x = x
    end function make_t

    function add_t(lhs, rhs) result(res)
        type(t), intent(in) :: lhs, rhs
        type(t) :: res
        res%x = lhs%x + rhs%x
    end function add_t
end module separate_compilation_abstract_iface_generic_01_a

module separate_compilation_abstract_iface_generic_01_b
    implicit none
    abstract interface
        subroutine f_generic(val)
            use separate_compilation_abstract_iface_generic_01_a
            integer, intent(inout) :: val
        end subroutine f_generic

        subroutine f_ctor(arg, out)
            use separate_compilation_abstract_iface_generic_01_a, only: t
            type(t), intent(in) :: arg
            integer, intent(out) :: out
        end subroutine f_ctor

        subroutine f_op(lhs, rhs, out)
            use separate_compilation_abstract_iface_generic_01_a, only: t, operator(.addt.)
            type(t), intent(in) :: lhs, rhs
            type(t), intent(out) :: out
        end subroutine f_op
    end interface
end module separate_compilation_abstract_iface_generic_01_b

module separate_compilation_abstract_iface_generic_01_c
    use separate_compilation_abstract_iface_generic_01_b
    implicit none
    procedure(f_generic) :: p_generic
    procedure(f_ctor) :: p_ctor
    procedure(f_op) :: p_op
end module separate_compilation_abstract_iface_generic_01_c

subroutine p_generic(val)
    use separate_compilation_abstract_iface_generic_01_a, only: g
    implicit none
    integer, intent(inout) :: val
    call g(val)
end subroutine p_generic

subroutine p_ctor(arg, out)
    use separate_compilation_abstract_iface_generic_01_a, only: t
    implicit none
    type(t), intent(in) :: arg
    integer, intent(out) :: out
    type(t) :: tmp
    tmp = t(arg%x * 2)
    out = tmp%x
end subroutine p_ctor

subroutine p_op(lhs, rhs, out)
    use separate_compilation_abstract_iface_generic_01_a, only: t, operator(.addt.)
    implicit none
    type(t), intent(in) :: lhs, rhs
    type(t), intent(out) :: out
    out = lhs .addt. rhs
end subroutine p_op
