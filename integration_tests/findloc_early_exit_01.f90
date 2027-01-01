program findloc_early_exit_01
    implicit none
    integer :: v(6), g(2, 4), c(2, 3, 2)
    integer :: empty(0), idx1(1), idx2(2), r4(4), r2(2), r23(2, 3)
    logical :: mv(6), mg(2, 4), back_flag
    real :: x(5)

    ! Rank 1: forward and back=.true. with multiple duplicates
    v = [3, 7, 2, 7, 7, 9]
    if (findloc(v, 7, dim=1) /= 2) error stop 1
    if (findloc(v, 7, dim=1, back=.true.) /= 5) error stop 2
    if (findloc(v, 99, dim=1) /= 0) error stop 3
    if (findloc(v, 99, dim=1, back=.true.) /= 0) error stop 4

    ! Runtime back flag
    back_flag = .false.
    if (findloc(v, 7, dim=1, back=back_flag) /= 2) error stop 5
    back_flag = .true.
    if (findloc(v, 7, dim=1, back=back_flag) /= 5) error stop 6

    ! Rank 1 without dim: forward and back=.true.
    idx1 = findloc(v, 7)
    if (idx1(1) /= 2) error stop 7
    idx1 = findloc(v, 7, back=.true.)
    if (idx1(1) /= 5) error stop 8

    ! Rank 1 with mask
    mv = [.true., .false., .true., .true., .false., .true.]
    if (findloc(v, 7, dim=1, mask=mv) /= 4) error stop 9
    if (findloc(v, 7, dim=1, mask=mv, back=.true.) /= 4) error stop 10
    if (findloc(v, 7, dim=1, mask=.false.) /= 0) error stop 11
    if (findloc(v, 7, dim=1, mask=.false., back=.true.) /= 0) error stop 12

    ! Empty array: must return 0 for both forward and back=.true.
    if (findloc(empty, 7, dim=1) /= 0) error stop 13
    if (findloc(empty, 7, dim=1, back=.true.) /= 0) error stop 14
    idx1 = findloc(empty, 7, back=.true.)
    if (idx1(1) /= 0) error stop 15

    ! Rank 2: dim=1 and dim=2, forward and back=.true.
    g = reshape([5, 5, 1, 5, 5, 2, 5, 5], [2, 4])
    r4 = findloc(g, 5, dim=1)
    if (any(r4 /= [1, 2, 1, 1])) error stop 16
    r4 = findloc(g, 5, dim=1, back=.true.)
    if (any(r4 /= [2, 2, 1, 2])) error stop 17
    r2 = findloc(g, 5, dim=2)
    if (any(r2 /= [1, 1])) error stop 18
    r2 = findloc(g, 5, dim=2, back=.true.)
    if (any(r2 /= [4, 4])) error stop 19

    ! Rank 2 without dim: exact reverse column-major order for back=.true.
    idx2 = findloc(g, 5)
    if (any(idx2 /= [1, 1])) error stop 20
    idx2 = findloc(g, 5, back=.true.)
    if (any(idx2 /= [2, 4])) error stop 21

    ! Rank 2 with mask and back=.true.
    mg = .true.
    mg(2, 4) = .false.
    r4 = findloc(g, 5, dim=1, mask=mg, back=.true.)
    if (any(r4 /= [2, 2, 1, 1])) error stop 22
    r2 = findloc(g, 5, dim=2, mask=mg, back=.true.)
    if (any(r2 /= [4, 2])) error stop 23

    ! Rank 3: dim=3 forward and back=.true.
    c = 1
    c(1, 2, 1) = 9
    c(1, 2, 2) = 9
    r23 = findloc(c, 9, dim=3)
    if (r23(1, 2) /= 1 .or. sum(r23) /= 1) error stop 24
    r23 = findloc(c, 9, dim=3, back=.true.)
    if (r23(1, 2) /= 2 .or. sum(r23) /= 2) error stop 25

    ! Real array
    x = [1.0, 2.5, 3.0, 2.5, 4.0]
    if (findloc(x, 2.5, dim=1) /= 2) error stop 26
    if (findloc(x, 2.5, dim=1, back=.true.) /= 4) error stop 27

    print *, "ok"
end program findloc_early_exit_01
