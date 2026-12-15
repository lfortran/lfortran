module all_any_fuse_01_mod
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan, ieee_positive_inf
    implicit none

    type :: raster_t
        integer :: samples
        integer :: limit
        real, allocatable :: depth(:, :, :)
    end type raster_t

contains

    pure logical function span_occluded(self, first, last, nearest) result(hidden)
        class(raster_t), intent(in) :: self
        integer, intent(in) :: first(2), last(2)
        real, intent(in) :: nearest
        integer :: x, y

        hidden = .false.
        if (self%samples > 1) then
            do y = first(2), last(2)
                do x = first(1), last(1)
                    if (.not. all(self%depth(:, x, y) > nearest)) return
                end do
            end do
        else
            do y = first(2), last(2)
                if (.not. all(self%depth(1, first(1):last(1), y) > nearest)) return
            end do
        end if
        hidden = .true.
    end function span_occluded

    pure logical function span_any_le_strided(self, first, last, nearest) result(hit)
        class(raster_t), intent(in) :: self
        integer, intent(in) :: first(2), last(2)
        real, intent(in) :: nearest
        integer :: y

        hit = .false.
        do y = first(2), last(2)
            if (any(self%depth(1, first(1):last(1):2, y) <= nearest)) then
                hit = .true.
                return
            end if
        end do
    end function span_any_le_strided

    pure logical function span_all_gt_rev(self, first, last, nearest) result(ok)
        class(raster_t), intent(in) :: self
        integer, intent(in) :: first(2), last(2)
        real, intent(in) :: nearest
        integer :: y

        ok = .false.
        do y = first(2), last(2)
            if (.not. all(self%depth(1, last(1):first(1):-1, y) > nearest)) return
        end do
        ok = .true.
    end function span_all_gt_rev

    pure logical function span_all_limit(self, y, nearest) result(ok)
        class(raster_t), intent(in) :: self
        integer, intent(in) :: y
        real, intent(in) :: nearest

        ok = all(self%depth(1, 1:self%limit, y) > nearest)
    end function span_all_limit

    pure logical function check_finite_2d(a, lo, hi) result(ok)
        real, intent(in) :: a(:, :)
        integer, intent(in) :: lo(2), hi(2)

        ok = all(ieee_is_finite(a(lo(1):hi(1), lo(2):hi(2))))
    end function check_finite_2d

end module all_any_fuse_01_mod

program all_any_fuse_01
    use all_any_fuse_01_mod
    implicit none

    type(raster_t) :: r
    real :: a(4, 3), b(4, 3), c(4, 3), d(4, 3)
    real :: cube(2, 3, 4)
    integer :: ia(6)
    logical(1) :: l1a(4), l1b(4)
    real, allocatable :: empty_arr(:)
    integer :: lo(2), hi(2)
    logical :: res

    ! 1. Multi-sample contiguous section: all(self%depth(:, x, y) > nearest)
    r%samples = 4
    r%limit = 5
    allocate(r%depth(4, 8, 6))
    r%depth = 2.0
    if (.not. span_occluded(r, [2, 2], [6, 5], 1.0)) error stop 1
    ! Early exit on first element
    r%depth(1, 2, 2) = 0.5
    if (span_occluded(r, [2, 2], [6, 5], 1.0)) error stop 2
    r%depth(1, 2, 2) = 2.0
    ! Late exit on last element
    r%depth(4, 6, 5) = 1.0
    if (span_occluded(r, [2, 2], [6, 5], 1.0)) error stop 3

    ! 2. Single-sample non-contiguous section with ArrayItem bounds
    r%samples = 1
    deallocate(r%depth)
    allocate(r%depth(1, 8, 6))
    r%depth = 2.0
    if (.not. span_occluded(r, [2, 2], [6, 5], 1.0)) error stop 4
    r%depth(1, 2, 2) = 0.5
    if (span_occluded(r, [2, 2], [6, 5], 1.0)) error stop 5
    r%depth(1, 2, 2) = 2.0
    r%depth(1, 6, 5) = 0.5
    if (span_occluded(r, [2, 2], [6, 5], 1.0)) error stop 6
    ! Empty slice (first > last) -> all returns .true., any returns .false.
    if (.not. span_occluded(r, [7, 2], [5, 5], 1.0)) error stop 7
    if (span_any_le_strided(r, [7, 2], [5, 5], 10.0)) error stop 8

    ! 3. Strided section with any(...)
    r%depth = 2.0
    r%depth(1, 3, 3) = 0.5  ! skipped by stride 2 starting at 2
    if (span_any_le_strided(r, [2, 2], [6, 5], 1.0)) error stop 9
    r%depth(1, 4, 3) = 0.5  ! hit by stride 2 (2, 4, 6)
    if (.not. span_any_le_strided(r, [2, 2], [6, 5], 1.0)) error stop 10

    ! 4. Negative stride section
    r%depth = 2.0
    if (.not. span_all_gt_rev(r, [2, 2], [6, 5], 1.0)) error stop 11
    r%depth(1, 5, 4) = 0.5
    if (span_all_gt_rev(r, [2, 2], [6, 5], 1.0)) error stop 12

    ! 5. StructInstanceMember bound
    r%depth = 2.0
    r%limit = 5
    r%depth(1, 6, 2) = 0.1  ! outside 1:self%limit
    if (.not. span_all_limit(r, 2, 1.0)) error stop 13
    r%depth(1, 5, 2) = 0.1  ! inside 1:self%limit
    if (span_all_limit(r, 2, 1.0)) error stop 14

    ! 6. 2D array-array comparisons and compound logical expressions
    a = 5.0
    b = 2.0
    c = 1.0
    d = 10.0
    if (.not. all(a > b .and. c < d)) error stop 15
    c(3, 2) = 12.0
    if (all(a > b .and. c < d)) error stop 16
    if (.not. any(c >= d)) error stop 17
    if (any(a < b)) error stop 18

    ! 7. 3D multi-dimensional short-circuit exit
    cube = 3.0
    if (.not. all(cube > 0.0)) error stop 19
    if (any(cube < 0.0)) error stop 20
    cube(1, 1, 1) = -1.0
    if (all(cube > 0.0)) error stop 21
    if (.not. any(cube < 0.0)) error stop 22
    cube(1, 1, 1) = 3.0
    cube(2, 3, 4) = -1.0
    if (all(cube > 0.0)) error stop 23
    if (.not. any(cube < 0.0)) error stop 24

    ! 8. Integer /= and .eqv. of reductions
    ia = [1, 2, 3, 4, 5, 6]
    if (.not. all(ia /= 0)) error stop 25
    res = all(ia > 0) .eqv. (.not. any(ia <= 0))
    if (.not. res) error stop 26
    ia(4) = 0
    if (all(ia /= 0)) error stop 27
    if (.not. any(ia == 0)) error stop 28

    ! 9. Empty allocatable array
    allocate(empty_arr(0))
    if (.not. all(empty_arr > 0.0)) error stop 29
    if (any(empty_arr > 0.0)) error stop 30

    ! 10. Elemental intrinsic inside all(...) with ArrayItem bounds
    a = 1.0
    lo = [2, 1]
    hi = [4, 3]
    if (.not. check_finite_2d(a, lo, hi)) error stop 31
    a(1, 1) = ieee_value(1.0, ieee_quiet_nan)  ! outside lo:hi
    if (.not. check_finite_2d(a, lo, hi)) error stop 32
    a(3, 2) = ieee_value(1.0, ieee_positive_inf)  ! inside lo:hi
    if (check_finite_2d(a, lo, hi)) error stop 33

    ! 11. Non-default logical kind
    l1a = [.true._1, .true._1, .true._1, .true._1]
    l1b = [.true._1, .false._1, .true._1, .true._1]
    if (.not. all(l1a .or. l1b)) error stop 34
    if (all(l1a .and. l1b)) error stop 35
    if (.not. any(.not. l1b)) error stop 36

    print *, "ok"
end program all_any_fuse_01
