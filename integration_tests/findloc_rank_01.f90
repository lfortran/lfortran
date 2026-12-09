program findloc_rank_01
    use iso_fortran_env, only: int64
    implicit none

    integer :: a3(2, 3, 2), a2(2, 3), a4(2, 2, 2, 2), a1(1, 1, 1)
    integer :: b3(-1:0, 2:3, 0:1)
    integer :: i, q3(3), q2(2), q4(4)
    integer(int64) :: q3_64(3)
    logical :: m2(2, 3), m3(2, 3, 2)

    a3 = reshape([(i, i = 1, 12)], [2, 3, 2])
    q3 = findloc(a3, 8)
    if (any(q3 /= [2, 1, 2])) error stop 1

    ! Duplicate value: test back=.false. (default) and back=.true.
    a3(2, 3, 2) = 8
    q3 = findloc(a3, 8)
    if (any(q3 /= [2, 1, 2])) error stop 2
    q3 = findloc(a3, 8, back=.true.)
    if (any(q3 /= [2, 3, 2])) error stop 3

    ! Missing value -> all zeros
    q3 = findloc(a3, 99)
    if (any(q3 /= [0, 0, 0])) error stop 4

    ! Assumed-shape rank-3 dummy (including 1x1x1)
    a1 = 0
    call check_assumed_shape(a1, 0, [1, 1, 1])
    call check_assumed_shape(a3, 8, [2, 1, 2])

    ! Rank-3 with array mask and scalar mask
    m3 = .true.
    m3(2, 1, 2) = .false.
    q3 = findloc(a3, 8, mask=m3)
    if (any(q3 /= [2, 3, 2])) error stop 5
    q3 = findloc(a3, 8, mask=.false.)
    if (any(q3 /= [0, 0, 0])) error stop 6

    ! Rank-2 with mask and back=.false. / back=.true.
    a2 = reshape([1, 2, 2, 3, 2, 4], [2, 3])
    m2 = reshape([.true., .false., .true., .true., .true., .true.], [2, 3])
    q2 = findloc(a2, 2, mask=m2)
    if (any(q2 /= [1, 2])) error stop 7
    q2 = findloc(a2, 2, mask=m2, back=.true.)
    if (any(q2 /= [1, 3])) error stop 8

    ! Rank-4 without dim
    a4 = reshape([(i, i = 1, 16)], [2, 2, 2, 2])
    q4 = findloc(a4, 11)
    if (any(q4 /= [1, 2, 1, 2])) error stop 9

    ! Non-1 lower bounds -> 1-based indices
    b3 = reshape([(i, i = 1, 8)], [2, 2, 2])
    q3 = findloc(b3, 6)
    if (any(q3 /= [2, 1, 2])) error stop 10

    ! Explicit kind=8
    q3_64 = findloc(a3, 8, kind=int64)
    if (any(q3_64 /= [2_int64, 1_int64, 2_int64])) error stop 11

    print *, "ok"

contains

    subroutine check_assumed_shape(arr, val, expected)
        integer, intent(in) :: arr(:, :, :)
        integer, intent(in) :: val, expected(3)
        integer :: pos(3)
        pos = findloc(arr, val)
        if (any(pos /= expected)) error stop 12
    end subroutine check_assumed_shape

end program findloc_rank_01
