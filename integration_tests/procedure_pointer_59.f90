program procedure_pointer_59
    use procedure_pointer_59_mod
    implicit none

    call check()
    if (f_add(3, 4) /= 7) error stop
    if (f_add(5) /= 10) error stop
    if (f_sub(10, 3) /= 7) error stop
    if (f_sub(5) /= -5) error stop

contains

    subroutine check()
        procedure(op_func), pointer :: p
        p => null()

        p => select_op(1)
        if (p(3, 4) /= 7) error stop
        if (p(5) /= 10) error stop

        p => select_op(2)
        if (p(10, 3) /= 7) error stop
        if (p(5) /= -5) error stop
    end subroutine check

end program procedure_pointer_59
