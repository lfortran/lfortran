module nocapture_readonly_01_mod
    implicit none
contains
    subroutine compute_bounds(scale_in, offset_in, lo_out, hi_out)
        real(8), intent(in) :: scale_in, offset_in
        real(8), intent(out) :: lo_out, hi_out
        lo_out = offset_in - scale_in
        hi_out = offset_in + scale_in
    end subroutine

    subroutine record_target(x_tgt, y_out)
        real(8), intent(in), target :: x_tgt
        real(8), intent(out) :: y_out
        real(8), pointer :: p
        p => x_tgt
        y_out = p * 2.0d0
    end subroutine
end module
