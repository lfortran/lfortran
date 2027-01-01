module transfer_57_mod
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
    implicit none

    real(real64), parameter :: qnan64 = transfer(int(z'7FF8000000000000', int64), 1.0_real64)
    real(real32), parameter :: qnan32 = transfer(int(z'7FC00000', int32), 1.0_real32)
    real(real64), parameter :: pos_inf64 = transfer(int(z'7FF0000000000000', int64), 1.0_real64)
    real(real64), parameter :: neg_inf64 = transfer(int(z'FFF0000000000000', int64), 1.0_real64)
    real(real64), parameter :: neg_zero64 = transfer(int(z'8000000000000000', int64), 1.0_real64)

    real(real32), parameter :: r32_from_real64_boz = real(z'3FF0000000000000', kind=real64)
    real(real32), parameter :: r32_from_dble_boz = dble(z'3FF0000000000000')

    type :: real_box_t
        real(real64) :: val
    end type real_box_t

    type(real_box_t), parameter :: boxed_qnan = &
        real_box_t(transfer(int(z'7FF8000000000000', int64), 1.0_real64))
end module transfer_57_mod
