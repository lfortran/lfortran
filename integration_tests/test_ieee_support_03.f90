program test_ieee_support_03
    ! X is optional in ieee_support_datatype, ieee_support_inf and
    ! ieee_support_nan, and the result is a scalar for an array X of any kind
    ! (F2018 17.11).
    use, intrinsic :: ieee_arithmetic
    implicit none
    integer, parameter :: sp = kind(1.0), dp = kind(1.0d0), qp = 16
    real(sp) :: a(4)
    real(dp) :: b(2, 3)
    real(qp) :: c(5)
    logical :: has(3)

    a = 0.5_sp
    b = 0.5_dp
    c = 0.5_qp

    has = [ieee_support_datatype(), ieee_support_inf(), ieee_support_nan()]
    if (.not. all(has)) error stop 1
    if (.not. (ieee_support_nan() .and. ieee_support_inf())) error stop 2

    if (size(shape(ieee_support_datatype(a))) /= 0) error stop 3
    if (size(shape(ieee_support_inf(b))) /= 0) error stop 4
    if (size(shape(ieee_support_nan(c))) /= 0) error stop 5
    if (size(shape(ieee_support_datatype(c))) /= 0) error stop 6
    has = .false.
    has(1) = ieee_support_datatype(c)
    has(2) = ieee_support_inf(c)
    has(3) = ieee_support_nan(c)
    if (.not. all(has)) error stop 7
    has = .false.
    has(1) = ieee_support_datatype(a(2))
    has(2) = ieee_support_inf(x=b(1, 2))
    has(3) = ieee_support_nan(x=c(3))
    if (.not. all(has)) error stop 8
    if (ieee_support_nan(1.0_dp) .neqv. ieee_support_nan(b)) error stop 9
    print *, has
end program
