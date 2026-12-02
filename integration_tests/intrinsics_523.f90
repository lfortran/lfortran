program intrinsics_523
    implicit none
    integer :: a(2, 2), c(2, 2), d3(2, 2, 2), lb(0:1, -1:0)
    logical :: m(2, 2), m_partial(2, 2), m3(2, 2, 2)

    a = reshape([4, 1, 4, 4], [2, 2])
    c = reshape([1, 4, 4, 4], [2, 2])
    m = .true.
    m_partial = reshape([.true., .false., .true., .false.], [2, 2])

    ! Rank-2 without mask
    if (any(findloc(a, 4) /= [1, 1])) error stop 1
    if (any(findloc(a, 4, back=.true.) /= [2, 2])) error stop 2
    if (any(findloc(a, 4, back=.false.) /= [1, 1])) error stop 3

    ! Rank-2 with array mask and back=.true. / .false.
    if (any(findloc(a, 4, mask=m) /= [1, 1])) error stop 4
    if (any(findloc(a, 4, mask=m, back=.true.) /= [2, 2])) error stop 5
    if (any(findloc(c, 4, mask=m) /= [2, 1])) error stop 6
    if (any(findloc(c, 4, mask=m, back=.true.) /= [2, 2])) error stop 7

    ! Rank-2 with scalar mask
    if (any(findloc(c, 4, mask=.true.) /= [2, 1])) error stop 8
    if (any(findloc(c, 4, mask=.true., back=.true.) /= [2, 2])) error stop 9
    if (any(findloc(c, 4, mask=.false.) /= [0, 0])) error stop 10
    if (any(findloc(c, 4, mask=.false., back=.true.) /= [0, 0])) error stop 11

    ! Rank-2 with partial mask
    if (any(findloc(a, 4, mask=m_partial) /= [1, 1])) error stop 12
    if (any(findloc(a, 4, mask=m_partial, back=.true.) /= [1, 2])) error stop 13

    ! Rank-2 with dim and mask
    if (any(findloc(a, 4, dim=1, mask=m_partial) /= [1, 1])) error stop 14
    if (any(findloc(a, 4, dim=1, mask=m) /= [1, 1])) error stop 15
    if (any(findloc(a, 4, dim=1, mask=m, back=.true.) /= [1, 2])) error stop 16
    if (any(findloc(a, 4, dim=2, mask=m) /= [1, 2])) error stop 17
    if (any(findloc(a, 4, dim=2, mask=m, back=.true.) /= [2, 2])) error stop 18
    if (any(findloc(a, 4, dim=2, mask=m_partial, back=.true.) /= [2, 0])) error stop 19

    ! Rank-1 with mask and back
    if (any(findloc([4, 1, 4], 4, mask=[.false., .true., .true.]) /= [3])) error stop 20
    if (any(findloc([4, 1, 4], 4, mask=[.true., .true., .true.], back=.true.) /= [3])) error stop 21
    if (findloc([4, 1, 4], 4, dim=1, mask=[.false., .true., .true.]) /= 3) error stop 22
    if (findloc([4, 1, 4], 4, dim=1, mask=[.true., .true., .true.], back=.true.) /= 3) error stop 23

    ! Rank-3 with mask and back
    d3 = reshape([4, 1, 4, 2, 3, 4, 4, 5], [2, 2, 2])
    m3 = .true.
    m3(1, 1, 1) = .false.
    m3(1, 2, 2) = .false.
    if (any(findloc(d3, 4) /= [1, 1, 1])) error stop 24
    if (any(findloc(d3, 4, back=.true.) /= [1, 2, 2])) error stop 25
    if (any(findloc(d3, 4, mask=m3) /= [1, 2, 1])) error stop 26
    if (any(findloc(d3, 4, mask=m3, back=.true.) /= [2, 1, 2])) error stop 27
    if (any(findloc(d3, 4, dim=1, mask=m3, back=.true.) /= reshape([0, 1, 2, 0], [2, 2]))) error stop 28

    ! Non-1 lower bounds return 1-based locations
    lb = reshape([1, 4, 4, 4], [2, 2])
    if (any(findloc(lb, 4, mask=.true.) /= [2, 1])) error stop 29
    if (any(findloc(lb, 4, mask=.true., back=.true.) /= [2, 2])) error stop 30

    print *, "ok"
end program
