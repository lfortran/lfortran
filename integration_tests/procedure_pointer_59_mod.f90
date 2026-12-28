module procedure_pointer_59_mod
    use procedure_pointer_59_iface
    implicit none

contains

    function f_add(a, b) result(res)
        integer, intent(in) :: a
        integer, intent(in), optional :: b
        integer :: res
        if (present(b)) then
            res = a + b
        else
            res = a * 2
        end if
    end function f_add

    function f_sub(a, b) result(res)
        integer, intent(in) :: a
        integer, intent(in), optional :: b
        integer :: res
        if (present(b)) then
            res = a - b
        else
            res = -a
        end if
    end function f_sub

    function select_op(which) result(res)
        integer, intent(in) :: which
        procedure(op_func), pointer :: res
        if (which == 1) then
            res => f_add
        else
            res => f_sub
        end if
    end function select_op

end module procedure_pointer_59_mod
