program intrinsics_522
    ! Array intrinsics of character arrays whose length is not a constant:
    ! the length n of the elements of [word(1:n), 'yo'] and of a dummy, and
    ! an assumed length
    implicit none
    character(len=5) :: word
    character(len=2) :: t2(2, 1)
    integer :: n

    word = 'hi'
    n = 2

    if (.not. ok(pack([word(1:n), 'yo'], [.true., .false.]), 2, ['hi'])) error stop 1
    if (.not. ok(cshift([word(1:n), 'yo'], 1), 2, ['yo', 'hi'])) error stop 2
    if (.not. ok(eoshift([word(1:n), 'yo'], 1, 'zz'), 2, ['yo', 'zz'])) error stop 3

    if (len(maxval([word(1:n), 'yo'])) /= 2) error stop 4
    if (maxval([word(1:n), 'yo']) /= 'yo') error stop 5
    if (len(minval([word(1:n), 'yo'])) /= 2) error stop 6
    if (minval([word(1:n), 'yo']) /= 'hi') error stop 7

    t2 = transpose(reshape([word(1:n), 'yo'], [1, 2]))
    if (t2(1, 1) /= 'hi' .or. t2(2, 1) /= 'yo') error stop 8

    call check(n, ['ab', 'cd'])
    call assumed_len(['xyz', 'abc'])

    print *, "OK"

contains

    ! maxval and minval of an assumed-length array, in the same file as those
    ! of arrays whose length is a run-time expression
    subroutine assumed_len(c)
        character(len=*), intent(in) :: c(:)
        if (len(maxval(c)) /= 3) error stop 10
        if (maxval(c) /= 'xyz') error stop 11
        if (minval(c) /= 'abc') error stop 12
    end subroutine assumed_len

    subroutine check(m, a)
        integer, intent(in) :: m
        character(len=m), intent(in) :: a(:)
        if (.not. ok(pack(a, [.false., .true.]), 2, ['cd'])) error stop 13
        if (maxval(a) /= 'cd') error stop 14
    end subroutine check

    ! `a` has length `n` and the values `x`
    logical function ok(a, n, x)
        character(len=*), intent(in) :: a(:), x(:)
        integer, intent(in) :: n
        ok = len(a) == n .and. size(a) == size(x)
        if (ok) ok = all(a == x)
    end function ok

end program intrinsics_522
