! Forwarding an optional (present or absent) assumed-type assumed-shape dummy
! `type(*), optional :: x(:)` / `x(:, :)` (both non-bind(c) and bind(c),
! intent(in) and intent(inout)) directly to an optional assumed-type
! assumed-size dummy `type(*), optional :: buf(*)` must not dereference a null
! descriptor when absent and must pack/unpack cleanly when present.
! (Separated from assumed_type_12/13 because GFortran 15.3 on CI segfaults in
! opt_fwd_shape when forwarding an absent optional type(*) x(:) to buf(*);
! GFortran 16.2 passes.)
module assumed_type_14_mod
    use, intrinsic :: iso_c_binding, only: c_int, c_loc, c_f_pointer
    implicit none

contains

    subroutine opt_leaf(buf, n, out)
        type(*), intent(in), target, optional :: buf(*)
        integer, intent(in) :: n
        integer(c_int), intent(out) :: out
        integer(c_int), pointer :: ib(:)
        if (present(buf)) then
            call c_f_pointer(c_loc(buf), ib, [n])
            out = sum(ib)
        else
            out = -1
        end if
    end subroutine

    subroutine opt_leaf_scale(buf, n, factor, was_present)
        type(*), intent(inout), target, optional :: buf(*)
        integer, intent(in) :: n
        integer(c_int), intent(in) :: factor
        logical, intent(out) :: was_present
        integer(c_int), pointer :: ib(:)
        if (present(buf)) then
            was_present = .true.
            call c_f_pointer(c_loc(buf), ib, [n])
            ib = ib * factor
        else
            was_present = .false.
        end if
    end subroutine

    subroutine opt_fwd_shape(x, out)
        type(*), intent(in), target, optional :: x(:)
        integer(c_int), intent(out) :: out
        if (present(x)) then
            call opt_leaf(x, size(x), out)
        else
            call opt_leaf(x, 0, out)
        end if
    end subroutine

    subroutine opt_fwd_shape_bindc(x, out) bind(c)
        type(*), intent(in), target, optional :: x(:)
        integer(c_int), intent(out) :: out
        if (present(x)) then
            call opt_leaf(x, int(size(x)), out)
        else
            call opt_leaf(x, 0, out)
        end if
    end subroutine

    subroutine opt_fwd_shape_2d(x, out)
        type(*), intent(in), target, optional :: x(:, :)
        integer(c_int), intent(out) :: out
        if (present(x)) then
            call opt_leaf(x, size(x), out)
        else
            call opt_leaf(x, 0, out)
        end if
    end subroutine

    subroutine opt_fwd_shape_inout(x, factor, was_present)
        type(*), intent(inout), target, optional :: x(:)
        integer(c_int), intent(in) :: factor
        logical, intent(out) :: was_present
        if (present(x)) then
            call opt_leaf_scale(x, size(x), factor, was_present)
        else
            call opt_leaf_scale(x, 0, factor, was_present)
        end if
    end subroutine

end module assumed_type_14_mod

program assumed_type_14
    use assumed_type_14_mod
    implicit none

    integer(c_int), target :: w(6) = [1, 2, 3, 4, 5, 6]
    integer(c_int), target :: m(3, 4)
    integer(c_int) :: is
    logical :: was_present
    integer :: i

    m = reshape([(int(i, c_int), i = 1, 12)], [3, 4])

    ! Non-bind(c) 1D optional type(*) x(:) -> optional type(*) buf(*)
    call opt_fwd_shape(w, is)
    if (is /= 21) error stop 1
    call opt_fwd_shape(w(1:6:2), is)
    if (is /= 9) error stop 2
    call opt_fwd_shape(out=is)
    if (is /= -1) error stop 3

    ! bind(c) 1D optional type(*) x(:) -> optional type(*) buf(*)
    call opt_fwd_shape_bindc(w, is)
    if (is /= 21) error stop 4
    call opt_fwd_shape_bindc(w(1:6:2), is)
    if (is /= 9) error stop 5
    call opt_fwd_shape_bindc(out=is)
    if (is /= -1) error stop 6

    ! Non-bind(c) 2D optional type(*) x(:, :) -> optional type(*) buf(*)
    call opt_fwd_shape_2d(m(1:3:2, 1:4:2), is)
    if (is /= 20) error stop 7
    call opt_fwd_shape_2d(out=is)
    if (is /= -1) error stop 8

    ! Copy-out path: optional intent(inout) strided and absent
    call opt_fwd_shape_inout(factor=10_c_int, was_present=was_present)
    if (was_present) error stop 9
    call opt_fwd_shape_inout(w(1:6:2), 10_c_int, was_present)
    if (.not. was_present) error stop 10
    if (any(w /= [10, 2, 30, 4, 50, 6])) error stop 11

    print *, "ok"
end program assumed_type_14
