program minloc_maxloc_mask_01
    implicit none
    integer :: a(2, 3), b(2, 2, 2), t(2, 3)
    integer :: nb(2:4, -1:3)
    integer, allocatable :: empty1(:, :), empty2(:, :)
    real(8) :: arr3(20, 4, 4), v(5)
    logical :: m3(20, 4, 4), mv(5), mt(2, 3), mnb(1:3, 1:5), mnb2(2:4, -1:3)
    logical :: flag
    logical(1) :: flag1
    logical(8) :: m8(2, 3)
    character(len=2) :: ch(2, 2)
    logical :: mch(2, 2)
    integer :: loc1(1), loc2(2), loc3(3), r3(3), r5(5)
    integer(8) :: loc2_8(2), loc3_8(3)
    integer :: i, j, k

    ! 1. Issue #18589: rank-2 and rank-3 with first element masked out
    a = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    loc2 = minloc(a, mask=a > 3)
    if (any(loc2 /= [2, 2])) error stop 1
    loc2 = maxloc(a, mask=a > 3)
    if (any(loc2 /= [2, 3])) error stop 2
    loc2 = minloc(a, mask=a > 0)
    if (any(loc2 /= [1, 1])) error stop 3
    loc2 = maxloc(a, mask=a > 0)
    if (any(loc2 /= [2, 3])) error stop 4
    loc2 = minloc(a)
    if (any(loc2 /= [1, 1])) error stop 5
    loc2 = maxloc(a)
    if (any(loc2 /= [2, 3])) error stop 6

    b = reshape([1, 2, 3, 4, 5, 6, 7, 8], [2, 2, 2])
    loc3 = minloc(b, mask=b > 3)
    if (any(loc3 /= [2, 2, 1])) error stop 7
    loc3 = maxloc(b, mask=b > 3)
    if (any(loc3 /= [2, 2, 2])) error stop 8

    ! 2. 3D (20, 4, 4) array where only element (17, 1, 1) or (17, 2, 3) is unmasked:
    !    previously triggered out-of-bounds access at (17, 17, 17)
    do k = 1, 4
        do j = 1, 4
            do i = 1, 20
                arr3(i, j, k) = -100.0d0 + dble(i + 20 * (j - 1) + 80 * (k - 1))
            end do
        end do
    end do
    m3 = .false.
    m3(17, 1, 1) = .true.
    loc3 = minloc(arr3, mask=m3)
    if (any(loc3 /= [17, 1, 1])) error stop 90
    loc3 = maxloc(arr3, mask=m3)
    if (any(loc3 /= [17, 1, 1])) error stop 91

    m3 = .false.
    m3(17, 2, 3) = .true.
    loc3 = minloc(arr3, mask=m3)
    if (any(loc3 /= [17, 2, 3])) error stop 9
    loc3 = maxloc(arr3, mask=m3)
    if (any(loc3 /= [17, 2, 3])) error stop 10

    ! Multiple unmasked elements including negative real(8) values
    arr3(17, 2, 3) = -50.0d0
    arr3(19, 4, 1) = -80.0d0
    arr3(2, 3, 4) = -5.0d0
    m3(19, 4, 1) = .true.
    m3(2, 3, 4) = .true.
    loc3 = minloc(arr3, mask=m3)
    if (any(loc3 /= [19, 4, 1])) error stop 11
    loc3 = maxloc(arr3, mask=m3)
    if (any(loc3 /= [2, 3, 4])) error stop 12

    ! All-false mask on 3D array
    m3 = .false.
    loc3 = minloc(arr3, mask=m3)
    if (any(loc3 /= [0, 0, 0])) error stop 13
    loc3 = maxloc(arr3, mask=m3)
    if (any(loc3 /= [0, 0, 0])) error stop 14

    ! 3. Rank-1 with negative real(8), first element masked out, ties, all-false
    v = [-10.0d0, -2.0d0, -5.0d0, -5.0d0, -3.0d0]
    mv = [.false., .true., .true., .true., .false.]
    loc1 = minloc(v, mask=mv)
    if (loc1(1) /= 3) error stop 15
    loc1 = minloc(v, mask=mv, back=.true.)
    if (loc1(1) /= 4) error stop 16
    loc1 = maxloc(v, mask=mv)
    if (loc1(1) /= 2) error stop 17
    loc1 = maxloc(v, mask=mv, back=.true.)
    if (loc1(1) /= 2) error stop 18
    mv = .false.
    loc1 = minloc(v, mask=mv)
    if (loc1(1) /= 0) error stop 19
    loc1 = maxloc(v, mask=mv)
    if (loc1(1) /= 0) error stop 20

    ! 4. Ties with back=.false. and back=.true. on rank-2 with mask
    t = reshape([5, 2, 2, 9, 9, 5], [2, 3])
    mt = t /= 5
    loc2 = minloc(t, mask=mt, back=.false.)
    if (any(loc2 /= [2, 1])) error stop 21
    loc2 = minloc(t, mask=mt, back=.true.)
    if (any(loc2 /= [1, 2])) error stop 22
    loc2 = maxloc(t, mask=mt, back=.false.)
    if (any(loc2 /= [2, 2])) error stop 23
    loc2 = maxloc(t, mask=mt, back=.true.)
    if (any(loc2 /= [1, 3])) error stop 24
    ! Masked-out elements strictly more extreme than unmasked elements
    t = reshape([10, 2, 2, 9, 9, 10], [2, 3])
    mt = t < 10
    loc2 = maxloc(t, mask=mt, back=.false.)
    if (any(loc2 /= [2, 2])) error stop 241
    if (any(maxloc(t, dim=2, mask=mt, back=.true.) /= [3, 2])) error stop 243
    if (any(minloc(t, dim=1, mask=mt, back=.true.) /= [2, 1, 1])) error stop 244
    t = reshape([-10, 2, 2, 9, 9, -10], [2, 3])
    mt = t > -10
    loc2 = minloc(t, mask=mt, back=.false.)
    if (any(loc2 /= [2, 1])) error stop 242

    ! 5. Scalar mask (.true. and .false.) and non-default logical kinds
    flag = .false.
    loc2 = minloc(a, mask=flag)
    if (any(loc2 /= [0, 0])) error stop 25
    loc2 = maxloc(a, mask=flag)
    if (any(loc2 /= [0, 0])) error stop 26
    loc3 = minloc(arr3, mask=flag)
    if (any(loc3 /= [0, 0, 0])) error stop 27
    flag = .true.
    loc2 = minloc(a, mask=flag)
    if (any(loc2 /= [1, 1])) error stop 28
    loc2 = maxloc(a, mask=flag)
    if (any(loc2 /= [2, 3])) error stop 29

    flag1 = .false._1
    loc2 = maxloc(a, mask=flag1)
    if (any(loc2 /= [0, 0])) error stop 30
    flag1 = .true._1
    loc2 = maxloc(a, mask=flag1)
    if (any(loc2 /= [2, 3])) error stop 31
    m8 = (a > 3)
    loc2 = minloc(a, mask=m8)
    if (any(loc2 /= [2, 2])) error stop 32
    loc2 = maxloc(a, mask=m8)
    if (any(loc2 /= [2, 3])) error stop 33

    ! 6. kind=8 on rank-2 and rank-3 with mask
    loc2_8 = minloc(a, mask=a > 3, kind=8)
    if (any(loc2_8 /= [2_8, 2_8])) error stop 34
    loc2_8 = maxloc(a, mask=.false., kind=8)
    if (any(loc2_8 /= [0_8, 0_8])) error stop 35
    m3 = .false.
    m3(17, 2, 3) = .true.
    loc3_8 = maxloc(arr3, mask=m3, kind=8)
    if (any(loc3_8 /= [17_8, 2_8, 3_8])) error stop 36

    ! 7. Non-1 lower bounds (both without mask and with masks having
    !    different or matching lower bounds, and with dim=)
    do j = -1, 3
        do i = 2, 4
            nb(i, j) = (i - 2) * 10 + (j + 1)
        end do
    end do
    ! nb(2, -1) = 0, nb(4, 3) = 24
    loc2 = minloc(nb)
    if (any(loc2 /= [1, 1])) error stop 37
    loc2 = maxloc(nb)
    if (any(loc2 /= [3, 5])) error stop 38

    ! Mask with 1-based bounds while nb has (2:4, -1:3)
    mnb = .false.
    mnb(2, 2) = .true.   ! corresponds to nb(3, 0) = 11
    mnb(3, 4) = .true.   ! corresponds to nb(4, 2) = 23
    loc2 = minloc(nb, mask=mnb)
    if (any(loc2 /= [2, 2])) error stop 39
    loc2 = maxloc(nb, mask=mnb)
    if (any(loc2 /= [3, 4])) error stop 40

    ! Mask with matching non-1 bounds
    mnb2 = .false.
    mnb2(3, 0) = .true.
    mnb2(4, 2) = .true.
    loc2 = minloc(nb, mask=mnb2)
    if (any(loc2 /= [2, 2])) error stop 41
    loc2 = maxloc(nb, mask=mnb2)
    if (any(loc2 /= [3, 4])) error stop 42

    ! Non-1 lower bounds with dim= and mask=
    r5 = minloc(nb, dim=1, mask=mnb)
    if (any(r5 /= [0, 2, 0, 3, 0])) error stop 43
    r3 = maxloc(nb, dim=2, mask=mnb)
    if (any(r3 /= [0, 2, 4])) error stop 44
    r5 = maxloc(nb, dim=1)
    if (any(r5 /= [3, 3, 3, 3, 3])) error stop 45
    r3 = minloc(nb, dim=2)
    if (any(r3 /= [1, 1, 1])) error stop 46

    ! Scalar mask with non-1 lower bounds
    loc2 = maxloc(nb, mask=flag)
    if (any(loc2 /= [3, 5])) error stop 47
    flag = .false.
    loc2 = minloc(nb, mask=flag)
    if (any(loc2 /= [0, 0])) error stop 48

    ! 8. Empty arrays (shape (3, 0) and (0, 3))
    allocate(empty1(3, 0), empty2(0, 3))
    loc2 = minloc(empty1)
    if (any(loc2 /= [0, 0])) error stop 49
    loc2 = maxloc(empty1)
    if (any(loc2 /= [0, 0])) error stop 50
    loc2 = minloc(empty2)
    if (any(loc2 /= [0, 0])) error stop 51
    loc2 = maxloc(empty2)
    if (any(loc2 /= [0, 0])) error stop 52
    loc2 = minloc(empty1, mask=.true.)
    if (any(loc2 /= [0, 0])) error stop 53
    loc2 = maxloc(empty1, mask=empty1 > 0)
    if (any(loc2 /= [0, 0])) error stop 54

    ! 9. Character rank-2 array with mask
    ch = reshape(["aa", "dd", "bb", "cc"], [2, 2])
    mch = reshape([.false., .false., .true., .true.], [2, 2])
    loc2 = minloc(ch, mask=mch)
    if (any(loc2 /= [1, 2])) error stop 55
    loc2 = maxloc(ch, mask=mch)
    if (any(loc2 /= [2, 2])) error stop 56

    print *, "ok"
end program minloc_maxloc_mask_01
