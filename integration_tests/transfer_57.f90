program transfer_57
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite, ieee_is_negative
    use transfer_57_mod
    implicit none

    real(real64), parameter :: local_qnan64 = transfer(int(z'7FF8000000000000', int64), 1.0_real64)
    real(real32), parameter :: local_qnan32 = transfer(int(z'7FC00000', int32), 1.0_real32)

    if (.not. ieee_is_nan(qnan64)) error stop 1
    if (qnan64 == qnan64) error stop 2
    if (.not. (qnan64 /= qnan64)) error stop 3
    if (ieee_is_finite(qnan64)) error stop 4
    if (transfer(qnan64, 0_int64) /= int(z'7FF8000000000000', int64)) error stop 5

    if (.not. ieee_is_nan(qnan32)) error stop 6
    if (qnan32 == qnan32) error stop 7
    if (.not. (qnan32 /= qnan32)) error stop 8
    if (ieee_is_finite(qnan32)) error stop 9
    if (transfer(qnan32, 0_int32) /= int(z'7FC00000', int32)) error stop 10

    if (.not. ieee_is_nan(local_qnan64)) error stop 11
    if (.not. ieee_is_nan(local_qnan32)) error stop 12
    if (.not. ieee_is_nan(boxed_qnan%val)) error stop 13

    if (ieee_is_nan(pos_inf64) .or. ieee_is_finite(pos_inf64) .or. ieee_is_negative(pos_inf64)) error stop 14
    if (ieee_is_nan(neg_inf64) .or. ieee_is_finite(neg_inf64) .or. .not. ieee_is_negative(neg_inf64)) error stop 15
    if (ieee_is_nan(neg_zero64) .or. .not. ieee_is_finite(neg_zero64) .or. .not. ieee_is_negative(neg_zero64)) error stop 16
    if (transfer(neg_zero64, 0_int64) /= int(z'8000000000000000', int64)) error stop 17

    if (r32_from_real64_boz /= 1.0_real32) error stop 18
    if (r32_from_dble_boz /= 1.0_real32) error stop 19

    print *, "ok"
end program transfer_57
