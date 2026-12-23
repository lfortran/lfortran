module where_36_mod
    implicit none

    type :: pair_t
        real :: x
    end type pair_t

contains

    elemental real function add_ten(v)
        real, intent(in) :: v
        add_ten = v + 10.0
    end function add_ten

    subroutine test_assumed_shape(t, jlabove, mask, t_up)
        real, intent(inout) :: t(:)
        integer, intent(in) :: jlabove(:)
        logical, intent(in) :: mask(:)
        real, intent(out) :: t_up(:)

        where (mask)
            t_up(:) = t(jlabove(:))
        elsewhere
            t_up(:) = t(:)
        end where

        ! Aliasing LHS and RHS on assumed-shape dummy with masked-out index 0
        where (mask)
            t(:) = t(jlabove(:))
        end where
    end subroutine test_assumed_shape

    subroutine test_char_assumed_len(s, idx, mask, s_out)
        character(len=*), intent(inout) :: s(:)
        integer, intent(in) :: idx(:)
        logical, intent(in) :: mask(:)
        character(len=*), intent(out) :: s_out(:)

        where (mask)
            s_out(:) = s(idx(:))
        elsewhere
            s_out(:) = s(:)
        end where

        where (mask)
            s(:) = s(idx(:))
        end where
    end subroutine test_char_assumed_len

end module where_36_mod

program where_36
    use where_36_mod
    implicit none

    integer :: jlabove(4) = [2, 3, 4, 0]
    integer :: perm(4) = [3, 1, 2, 0]
    real :: t(4), t_up(4)
    real(8) :: t8(4)
    logical :: mask2(4)

    ! 2D and 3D UKCA-style cases
    real :: nd0(4, 3), nd0_up(4, 3)
    real :: md0(4, 3, 2), md0_up(4, 3, 2)
    integer :: imode, icp

    ! 2D vector subscript + triplet section / two vector subscripts
    real :: a2(4, 4), y2(4, 4), y2_strided(4, 2)
    logical :: mask2d(4, 4), mask2d_s(4, 2)
    integer :: idx2(2)

    ! LHS vector subscript and nested expressions (#15595, #15313, #19515)
    integer :: arr(3), brr(3), d(4), idx3(3), p(4), idx4(4)
    logical :: f3(3)

    ! Non-1 lower bounds
    real :: lb_t(0:3), lb_out(0:3)
    integer :: lb_idx(0:3)
    logical :: lb_mask(0:3)

    ! Character and derived type arrays
    character(len=3) :: cs(4), cs_out(4)
    type(pair_t) :: ps(4)
    real :: ps_out(4)

    ! Allocatable arrays
    real, allocatable :: at(:), at_up(:)
    integer, allocatable :: aidx(:)
    logical, allocatable :: amask(:)

    ! 1. UKCA MRE: vector subscript with slice, masked-out index == 0
    t = [10.0, 20.0, 30.0, 40.0]
    mask2 = (jlabove > 0)
    where (mask2)
        t_up(:) = t(jlabove(:))
    elsewhere
        t_up(:) = t(:)
    end where
    if (any(abs(t_up - [20.0, 30.0, 40.0, 40.0]) > 1e-6)) error stop 1

    ! 2. Whole-array vector subscript without (:) (#15595)
    t_up = -1.0
    where (mask2)
        t_up = t(jlabove)
    elsewhere
        t_up = t
    end where
    if (any(abs(t_up - [20.0, 30.0, 40.0, 40.0]) > 1e-6)) error stop 2

    ! 3. Nested expressions, unary minus, elemental intrinsic, user elemental, cast
    t_up = -1.0
    where (mask2)
        t_up(:) = 2.0 * t(jlabove(:)) + 1.0
    elsewhere
        t_up(:) = -t(:)
    end where
    if (any(abs(t_up - [41.0, 61.0, 81.0, -40.0]) > 1e-6)) error stop 3

    t_up = 0.0
    where (mask2)
        t_up = -t(jlabove)
    end where
    if (any(abs(t_up - [-20.0, -30.0, -40.0, 0.0]) > 1e-6)) error stop 4

    t_up = 0.0
    where (mask2)
        t_up = sqrt(2.0 * t(jlabove)) + add_ten(t(jlabove) + 1.0)
    end where
    if (any(abs(t_up(1:3) - (sqrt([40.0, 60.0, 80.0]) + [31.0, 41.0, 51.0])) > 1e-5)) error stop 5
    if (abs(t_up(4)) > 1e-6) error stop 6

    t8 = 0.0d0
    where (mask2)
        t8 = 2.0d0 * t(jlabove) + 1.0d0
    end where
    if (any(abs(t8 - [41.0d0, 61.0d0, 81.0d0, 0.0d0]) > 1.0d-6)) error stop 7

    ! 4. UKCA 2D and 3D: vector subscript + scalar indices
    do imode = 1, 3
        nd0(:, imode) = [1.0, 2.0, 3.0, 4.0] * real(imode)
        do icp = 1, 2
            md0(:, imode, icp) = [1.0, 2.0, 3.0, 4.0] * real(imode * 10 + icp)
        end do
    end do
    nd0_up = -99.0
    md0_up = -99.0
    imode = 2
    icp = 2
    where (mask2(:))
        nd0_up(:, imode) = nd0(jlabove(:), imode)
        md0_up(:, imode, icp) = md0(jlabove(:), imode, icp)
    elsewhere
        nd0_up(:, imode) = nd0(:, imode)
        md0_up(:, imode, icp) = md0(:, imode, icp)
    end where
    if (any(abs(nd0_up(:, 2) - [4.0, 6.0, 8.0, 8.0]) > 1e-6)) error stop 8
    if (any(abs(md0_up(:, 2, 2) - [44.0, 66.0, 88.0, 88.0]) > 1e-6)) error stop 9

    ! 5. 2D array with vector subscript + triplet section (both dim orders and strided)
    do icp = 1, 4
        a2(:, icp) = [10.0, 20.0, 30.0, 40.0] + real(icp)
    end do
    mask2d = .false.
    mask2d(1:3, :) = .true.
    y2 = -1.0
    where (mask2d)
        y2(:, :) = a2(jlabove(:), :)
    elsewhere
        y2(:, :) = a2(:, :)
    end where
    do icp = 1, 4
        if (any(abs(y2(:, icp) - ([20.0, 30.0, 40.0, 40.0] + real(icp))) > 1e-6)) error stop 10
    end do

    mask2d = .false.
    mask2d(:, 1:3) = .true.
    y2 = -1.0
    where (mask2d)
        y2(:, :) = a2(:, jlabove(:))
    elsewhere
        y2(:, :) = 0.0
    end where
    if (any(abs(y2(1, :) - [12.0, 13.0, 14.0, 0.0]) > 1e-6)) error stop 11
    if (any(abs(y2(4, :) - [42.0, 43.0, 44.0, 0.0]) > 1e-6)) error stop 12

    mask2d_s = .false.
    mask2d_s(1:3, :) = .true.
    y2_strided = -1.0
    where (mask2d_s)
        y2_strided(:, :) = a2(jlabove(:), 4:2:-2)
    end where
    if (any(abs(y2_strided(1:3, 1) - [24.0, 34.0, 44.0]) > 1e-6)) error stop 13
    if (any(abs(y2_strided(1:3, 2) - [22.0, 32.0, 42.0]) > 1e-6)) error stop 14
    if (any(abs(y2_strided(4, :) - [-1.0, -1.0]) > 1e-6)) error stop 15

    ! 6. 2D array with TWO vector subscripts
    idx2 = [4, 2]
    y2_strided = -1.0
    where (mask2d_s)
        y2_strided = a2(jlabove, idx2)
    end where
    if (any(abs(y2_strided(1:3, 1) - [24.0, 34.0, 44.0]) > 1e-6)) error stop 16
    if (any(abs(y2_strided(1:3, 2) - [22.0, 32.0, 42.0]) > 1e-6)) error stop 17

    ! 7. Vector subscript on LHS (#19515) including masked-out index 0
    f3 = [.true., .false., .true.]
    idx3 = [1, 0, 3]
    d = 0
    where (f3)
        d(idx3) = 1
    end where
    if (any(d /= [1, 0, 1, 0])) error stop 18

    d = 0
    where (mask2)
        d(jlabove) = [11, 22, 33, 44]
    end where
    if (any(d /= [0, 11, 22, 33])) error stop 19

    ! 8. #15313: array constant vector subscript inside expression
    arr = [1, 2, 3]
    brr = [1, 2, 3]
    where (brr > 1) arr = brr([3, 2, 1]) + 3
    if (any(arr /= [1, 5, 4])) error stop 20

    ! 8b. #15596: earlier WHERE statement updates vector subscript variable
    arr = [1, 2, 3]
    brr = [10, 20, 30]
    f3 = [.true., .true., .true.]
    where (f3)
        arr = 4 - arr
        idx3 = brr(arr) + 1
    end where
    if (any(arr /= [3, 2, 1])) error stop 34
    if (any(idx3 /= [31, 21, 11])) error stop 35

    ! 9. Aliasing LHS and RHS (self-referencing permutation with masked-out index 0)
    t = [10.0, 20.0, 30.0, 40.0]
    where (mask2)
        t(:) = t(perm(:))
    end where
    if (any(abs(t - [30.0, 10.0, 20.0, 40.0]) > 1e-6)) error stop 21

    ! Aliasing in nested expression
    t = [10.0, 20.0, 30.0, 40.0]
    where (mask2)
        t(:) = 2.0 * t(perm(:)) + 1.0
    end where
    if (any(abs(t - [61.0, 21.0, 41.0, 40.0]) > 1e-6)) error stop 22

    ! Aliasing with LHS vector subscript
    t = [10.0, 20.0, 30.0, 40.0]
    where (mask2)
        t(perm) = t(:) + 5.0
    end where
    if (any(abs(t - [25.0, 35.0, 15.0, 40.0]) > 1e-6)) error stop 23

    ! Aliasing inside nested WHERE and ELSEWHERE
    t = [10.0, 20.0, 30.0, 40.0]
    where (.not. mask2)
        t(:) = -t(:)
    elsewhere
        t(:) = t(perm(:))
    end where
    if (any(abs(t - [30.0, 10.0, 20.0, -40.0]) > 1e-6)) error stop 24

    ! 10. Nested vector subscript where outer index is 0 at false mask position
    idx4 = [4, 2, 3, 1]
    p = [2, 3, 4, 0]
    t = [10.0, 20.0, 30.0, 40.0]
    t_up = -1.0
    where (mask2)
        t_up = t(idx4(p))
    end where
    if (any(abs(t_up - [20.0, 30.0, 10.0, -1.0]) > 1e-6)) error stop 25

    ! 11. Masked ELSEWHERE condition with vector subscript (0 where first mask is true)
    t = [10.0, 20.0, 30.0, 40.0]
    t_up = 0.0
    where (.not. mask2)
        t_up = -1.0
    elsewhere (t(jlabove) > 25.0)
        t_up = t(jlabove)
    end where
    if (any(abs(t_up - [0.0, 30.0, 40.0, -1.0]) > 1e-6)) error stop 26

    ! 12. Non-1 lower bounds
    lb_t = [10.0, 20.0, 30.0, 40.0]
    lb_idx = [1, 2, 3, -5]
    lb_mask = (lb_idx >= 0)
    lb_out = -1.0
    where (lb_mask)
        lb_out = lb_t(lb_idx)
    elsewhere
        lb_out = lb_t
    end where
    if (any(abs(lb_out - [20.0, 30.0, 40.0, 40.0]) > 1e-6)) error stop 27

    ! 13. Non-elemental reduction (SUM) on vector subscript inside WHERE
    t = [10.0, 20.0, 30.0, 40.0]
    idx2 = [1, 3]
    t_up = 0.0
    where (mask2)
        t_up = sum(t(idx2)) + t(jlabove)
    end where
    if (any(abs(t_up - [60.0, 70.0, 80.0, 0.0]) > 1e-6)) error stop 28

    ! 14. Assumed-shape dummy arguments and allocatable arrays (including aliasing)
    allocate(at(4), at_up(4), aidx(4), amask(4))
    at = [10.0, 20.0, 30.0, 40.0]
    aidx = [3, 1, 2, 0]
    amask = (aidx > 0)
    call test_assumed_shape(at, aidx, amask, at_up)
    if (any(abs(at_up - [30.0, 10.0, 20.0, 40.0]) > 1e-6)) error stop 29
    if (any(abs(at - [30.0, 10.0, 20.0, 40.0]) > 1e-6)) error stop 30

    ! 15. Character arrays (including assumed-length dummy and aliasing)
    cs = ["aaa", "bbb", "ccc", "ddd"]
    call test_char_assumed_len(cs, perm, mask2, cs_out)
    if (any(cs_out /= ["ccc", "aaa", "bbb", "ddd"])) error stop 31
    if (any(cs /= ["ccc", "aaa", "bbb", "ddd"])) error stop 32

    ! 16. Component of vector-subscripted derived-type array (bare and nested)
    ps(1)%x = 10.0; ps(2)%x = 20.0; ps(3)%x = 30.0; ps(4)%x = 40.0
    ps_out = -1.0
    where (mask2)
        ps_out = ps(jlabove)%x
    end where
    if (any(abs(ps_out - [20.0, 30.0, 40.0, -1.0]) > 1e-6)) error stop 33

    ps_out = -1.0
    where (mask2)
        ps_out = 2.0 * ps(jlabove)%x + 1.0
    end where
    if (any(abs(ps_out - [41.0, 61.0, 81.0, -1.0]) > 1e-6)) error stop 36

    print *, "ok"
end program where_36
