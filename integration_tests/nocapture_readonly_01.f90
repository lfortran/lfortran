program nocapture_readonly_01
    use nocapture_readonly_01_mod, only: compute_bounds, record_target
    implicit none

    integer, parameter :: n = 16
    real(8), target :: buf(n), mask_buf(n)
    real(8), pointer :: arr(:), mask_arr(:)
    real(8) :: scale_val, offset_val, lo, hi, doubled
    real(8), target :: tgt_val
    integer :: i

    scale_val = 2.5d0
    offset_val = 5.0d0
    tgt_val = 3.0d0

    call compute_bounds(scale_val, offset_val, lo, hi)
    call record_target(tgt_val, doubled)

    if (abs(scale_val - 2.5d0) > 1.0d-12) error stop
    if (abs(offset_val - 5.0d0) > 1.0d-12) error stop
    if (abs(lo - 2.5d0) > 1.0d-12) error stop
    if (abs(hi - 7.5d0) > 1.0d-12) error stop
    if (abs(doubled - 6.0d0) > 1.0d-12) error stop

    do i = 1, n
        buf(i) = real(i, 8)
        mask_buf(i) = real(i, 8)
    end do

    arr => buf
    mask_arr => mask_buf

    where (mask_arr >= lo .and. mask_arr <= hi)
        arr = arr * scale_val + offset_val
    elsewhere
        arr = arr - doubled
    end where

    do i = 1, n
        if (real(i, 8) >= 2.5d0 .and. real(i, 8) <= 7.5d0) then
            if (abs(buf(i) - (real(i, 8) * 2.5d0 + 5.0d0)) > 1.0d-12) error stop
        else
            if (abs(buf(i) - (real(i, 8) - 6.0d0)) > 1.0d-12) error stop
        end if
    end do
end program
