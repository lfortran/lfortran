module test_ieee_srk_mod
    use, intrinsic :: ieee_arithmetic, only: ieee_selected_real_kind
    implicit none
    integer, parameter :: pREAL = ieee_selected_real_kind(15, 307)
    real(ieee_selected_real_kind(15, 307)) :: mod_x
end module

program test_ieee_selected_real_kind_01
    use, intrinsic :: ieee_arithmetic
    use test_ieee_srk_mod, only: pREAL, mod_x
    implicit none

    integer, parameter :: k1 = ieee_selected_real_kind(6, 37)
    integer, parameter :: k2 = ieee_selected_real_kind(15, 307)
    integer, parameter :: k3 = ieee_selected_real_kind(30, 300)
    integer, parameter :: k4 = ieee_selected_real_kind(p=15, r=307, radix=2)
    integer, parameter :: k5 = ieee_selected_real_kind(p=15)
    integer, parameter :: k6 = ieee_selected_real_kind(r=307)
    integer, parameter :: k7 = ieee_selected_real_kind()
    integer, parameter :: k8 = ieee_selected_real_kind(radix=2)
    integer, parameter :: k_bad_p = ieee_selected_real_kind(1000, 37)
    integer, parameter :: k_bad_r = ieee_selected_real_kind(6, 100000)
    integer, parameter :: k_bad_pr = ieee_selected_real_kind(1000, 100000)
    integer, parameter :: k_bad_radix = ieee_selected_real_kind(6, 37, 10)
    integer, parameter :: k_bad_radix_only = ieee_selected_real_kind(radix=10)
    real(ieee_selected_real_kind(6, 37)) :: sp_x
    real(ieee_selected_real_kind(15, 307)) :: dp_x

    integer :: p, r, rad

    if (pREAL /= 8) error stop 1
    if (kind(mod_x) /= 8) error stop 2
    if (kind(sp_x) /= 4) error stop 3
    if (kind(dp_x) /= 8) error stop 4
    if (k1 /= 4) error stop 5
    if (k2 /= 8) error stop 6
    if (k3 < 10) error stop 7
    if (k4 /= 8) error stop 8
    if (k5 /= 8) error stop 9
    if (k6 /= 8) error stop 10
    if (k7 /= 4) error stop 11
    if (k8 /= 4) error stop 12
    if (k_bad_p /= -1) error stop 13
    if (k_bad_r /= -2) error stop 14
    if (k_bad_pr /= -3) error stop 15
    if (k_bad_radix /= -5) error stop 16
    if (k_bad_radix_only /= -5) error stop 17

    ! Runtime calls
    p = 6; r = 37
    if (ieee_selected_real_kind(p, r) /= 4) error stop 18
    p = 15; r = 307
    if (ieee_selected_real_kind(p, r) /= 8) error stop 19
    rad = 2
    if (ieee_selected_real_kind(p=p, r=r, radix=rad) /= 8) error stop 20
    if (ieee_selected_real_kind(p=p) /= 8) error stop 21
    if (ieee_selected_real_kind(r=r) /= 8) error stop 22
    rad = 10
    if (ieee_selected_real_kind(6, 37, rad) /= -5) error stop 23
    if (ieee_selected_real_kind(radix=rad) /= -5) error stop 24
    p = 1000; r = 37
    if (ieee_selected_real_kind(p, r) /= -1) error stop 25
    p = 6; r = 100000
    if (ieee_selected_real_kind(p, r) /= -2) error stop 26
    p = 1000; r = 100000
    if (ieee_selected_real_kind(p, r) /= -3) error stop 27

    call test_renamed()
    print '(A)', 'ok'
contains
    subroutine test_renamed()
        use, intrinsic :: ieee_arithmetic, only: my_srk => ieee_selected_real_kind
        integer, parameter :: kr = my_srk(15, 307)
        if (kr /= 8) error stop 28
        if (my_srk() /= 4) error stop 29
    end subroutine
end program
