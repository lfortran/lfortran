subroutine seq_callee(p, res)
    implicit none
    type seq_t
        sequence
        integer :: a
        double precision :: b
    end type seq_t
    type(seq_t), intent(in) :: p
    double precision, intent(out) :: res
    res = dble(p%a) + p%b
end subroutine

subroutine seq_caller(p, res)
    implicit none
    type seq_t
        sequence
        integer :: a
        double precision :: b
    end type seq_t
    type(seq_t), intent(in) :: p
    double precision, intent(out) :: res
    call seq_callee(p, res)
end subroutine

program derived_types_cross_scope_call_01
    implicit none
    type seq_t
        sequence
        integer :: a
        double precision :: b
    end type seq_t
    type(seq_t) :: p
    double precision :: res

    p%a = 10
    p%b = 2.5d0
    call seq_caller(p, res)
    if (abs(res - 12.5d0) > 1.0d-12) error stop 1
    print *, "ok"
end program
