! Call through a procedure pointer component whose interface has optional
! assumed-shape dummies, with the optional arguments absent, from a separately
! compiled file (#17331)
program separate_compilation_84
    use separate_compilation_84a, only: deriv_dt, deriv_init
    implicit none
    type(deriv_dt) :: g
    real :: rhs(3, 3), u(2, 3), f(2, 3)

    rhs = 2.0
    u = 1.0
    call deriv_init(g)
    call g%matmul(rhs, u, f, 0)
    if (any(f /= 2.0)) error stop 'wrong result'
    print '(a)', 'ok'
end program separate_compilation_84
