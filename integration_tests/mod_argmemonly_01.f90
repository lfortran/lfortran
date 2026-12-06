program mod_argmemonly_01
    use iso_fortran_env, only: dp => real64
    use mod_argmemonly_01_mod
    implicit none
    real(dp) :: r1, r2
    integer :: s

    call set_state(42)
    s = get_state()
    if (s /= 42) error stop 1

    call set_state(99)
    if (get_state() /= 99) error stop 2

    r1 = leaf_math(4.0_dp, 3.0_dp)
    if (abs(r1 - 13.0_dp) > 1.0e-12_dp) error stop 3

    r2 = pure_with_mod_read(2.75_dp)
    if (abs(r2 - 4.0_dp) > 1.0e-12_dp) error stop 4

    print *, "ok"
end program mod_argmemonly_01
