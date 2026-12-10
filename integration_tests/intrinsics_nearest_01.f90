program intrinsics_nearest_01
    use, intrinsic :: iso_fortran_env, only: REAL32, REAL64, REAL128
    implicit none

    real(REAL128) :: x128, up128, dn128, r128
    real(REAL64) :: x64, r64
    real(REAL32) :: x32, r32

    ! Reference values using matching kinds
    real(REAL128), parameter :: ref_dn128 = nearest(1.0_REAL128, -1.0_REAL128)
    real(REAL128), parameter :: ref_up128 = nearest(1.0_REAL128,  1.0_REAL128)
    real(REAL64),  parameter :: ref_dn64  = nearest(1.0_REAL64,  -1.0_REAL64)
    real(REAL64),  parameter :: ref_up64  = nearest(1.0_REAL64,   1.0_REAL64)
    real(REAL32),  parameter :: ref_dn32  = nearest(1.0_REAL32,  -1.0_REAL32)
    real(REAL32),  parameter :: ref_up32  = nearest(1.0_REAL32,   1.0_REAL32)

    ! Compile-time constant folding with REAL128 X and smaller-kind S
    real(REAL128), parameter :: ct_128_32_dn = nearest(1.0_REAL128, -1.0_REAL32)
    real(REAL128), parameter :: ct_128_32_up = nearest(1.0_REAL128,  1.0_REAL32)
    real(REAL128), parameter :: ct_128_64_dn = nearest(1.0_REAL128, -1.0_REAL64)
    real(REAL128), parameter :: ct_128_64_up = nearest(1.0_REAL128,  1.0_REAL64)

    ! Compile-time constant folding with smaller-kind X and REAL128 S (including tiny subnormal S)
    real(REAL64),  parameter :: ct_64_128_dn = nearest(1.0_REAL64, -1.0_REAL128)
    real(REAL64),  parameter :: ct_64_128_up = nearest(1.0_REAL64,  1.0e-4000_REAL128)
    real(REAL32),  parameter :: ct_32_128_dn = nearest(1.0_REAL32, -1.0e-4000_REAL128)
    real(REAL32),  parameter :: ct_32_128_up = nearest(1.0_REAL32,  1.0_REAL128)

    if (ct_128_32_dn /= ref_dn128) error stop 1
    if (ct_128_32_up /= ref_up128) error stop 2
    if (ct_128_64_dn /= ref_dn128) error stop 3
    if (ct_128_64_up /= ref_up128) error stop 4
    if (ct_64_128_dn /= ref_dn64)  error stop 5
    if (ct_64_128_up /= ref_up64)  error stop 6
    if (ct_32_128_dn /= ref_dn32)  error stop 7
    if (ct_32_128_up /= ref_up32)  error stop 8

    ! Runtime calls with mixed-kind S
    x128 = 1.0_REAL128
    dn128 = nearest(x128, -1.0_REAL32)
    up128 = nearest(x128,  1.0_REAL32)
    if (dn128 /= ref_dn128) error stop 11
    if (up128 /= ref_up128) error stop 12

    dn128 = nearest(x128, -1.0_REAL64)
    up128 = nearest(x128,  1.0_REAL64)
    if (dn128 /= ref_dn128) error stop 13
    if (up128 /= ref_up128) error stop 14

    r128 = nearest(x128, -1.0_REAL128)
    if (r128 /= ref_dn128) error stop 15

    x64 = 1.0_REAL64
    r64 = nearest(x64, -1.0_REAL128)
    if (r64 /= ref_dn64) error stop 16

    x32 = 1.0_REAL32
    r32 = nearest(x32, -1.0_REAL128)
    if (r32 /= ref_dn32) error stop 17

    print *, "ok"
end program intrinsics_nearest_01
