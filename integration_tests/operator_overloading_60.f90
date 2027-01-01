! The specific procedure of an operator or of an assignment interface has the
! name of a generic interface
module operator_overloading_60_m
    use operator_overloading_60_ops
    implicit none
    ! An operator interface for a procedure that is use associated together with
    ! the generic interface of its name
    interface operator(.plus.)
        procedure add
    end interface
contains
    subroutine local_interface()
        use operator_overloading_60_ops, only: t, mul
        type(t) :: u
        interface operator(.times.)
            procedure mul
        end interface
        u = t(3) .times. t(4)
        if (u%i /= 12) error stop
        u = t(3) .plus. t(4)
        if (u%i /= 7) error stop
    end subroutine
end module

program operator_overloading_60
    use operator_overloading_60_m
    use operator_overloading_60_ops, only: t, add, mul, neg, sub, asg, operator(+), &
        operator(-), operator(*), operator(.p.), operator(.neg.), assignment(=)
    implicit none
    type(t) :: u
    u = t(1) + t(2)
    if (u%i /= 3) error stop
    u = t(1) + 2
    if (u%i /= 21) error stop
    u = add(t(1), t(4))
    if (u%i /= 5) error stop
    u = add(t(1), t(4), t(5))
    if (u%i /= 10) error stop
    u = t(3)*t(5)
    if (u%i /= 15) error stop
    u = mul(t(3), t(6))
    if (u%i /= 18) error stop
    u = t(3) .p. t(5)
    if (u%i /= 8) error stop
    u = t(3) .p. 5
    if (u%i /= 15) error stop
    u = .neg. t(3)
    if (u%i /= -3) error stop
    u = neg(t(4))
    if (u%i /= -4) error stop
    u = t(3) - t(5)
    if (u%i /= -2) error stop
    u = -t(6)
    if (u%i /= -6) error stop
    u = sub(t(3), 5)
    if (u%i /= -47) error stop
    u = 7
    if (u%i /= 7) error stop
    u = 2.0
    if (u%i /= 200) error stop
    call asg(u, 8)
    if (u%i /= 8) error stop
    u = t(3) .plus. t(5)
    if (u%i /= 8) error stop
    call local_interface()
end program
