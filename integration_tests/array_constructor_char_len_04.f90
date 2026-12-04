program array_constructor_char_len_04
    ! A deferred-length array assigned a constructor without a type-spec, or
    ! an array intrinsic of one, takes the length of its first element
    implicit none
    character(len=5) :: word
    character(len=10) :: base, sfx
    character(len=:), allocatable :: words(:), d(:), r2(:,:), s
    integer :: k, n

    word = 'hi'
    words = [trim(word), 'yo']
    if (len(words) /= 2 .or. size(words) /= 2) error stop 1
    if (words(1) /= 'hi' .or. words(2) /= 'yo') error stop 2

    base = 'run'
    sfx = 'end'
    words = [trim(base)//'_x', trim(base)//'_y']
    if (len(words) /= 5 .or. size(words) /= 2) error stop 3
    if (words(1) /= 'run_x' .or. words(2) /= 'run_y') error stop 4

    words = [trim(base)//'_'//trim(sfx), 'abc_def']
    if (len(words) /= 7) error stop 5
    if (words(1) /= 'run_end' .or. words(2) /= 'abc_def') error stop 6

    words = pack([trim(word), 'yo'], [.false., .true.])
    if (len(words) /= 2 .or. size(words) /= 1) error stop 7
    if (words(1) /= 'yo') error stop 8

    words = cshift([trim(word)//'!', 'yo!'], 1)
    if (len(words) /= 3) error stop 9
    if (words(1) /= 'yo!' .or. words(2) /= 'hi!') error stop 10

    ! A function called in the first element is called once
    d = ['ab ', 'cde']
    k = 0
    words = [d(nxt()), 'xyz']
    if (k /= 1) error stop 11
    if (len(words) /= 3) error stop 12
    if (words(1) /= 'ab' .or. words(2) /= 'xyz') error stop 13

    ! Array intrinsics of characters whose length is not a constant
    n = 2
    words = eoshift([word(1:n), 'yo'], 1, 'zz')
    if (len(words) /= 2 .or. size(words) /= 2) error stop 14
    if (words(1) /= 'yo' .or. words(2) /= 'zz') error stop 15

    s = maxval([word(1:n), 'yo'])
    if (len(s) /= 2 .or. s /= 'yo') error stop 16
    s = minval([word(1:n), 'yo'])
    if (len(s) /= 2 .or. s /= 'hi') error stop 17

    r2 = transpose(reshape([word(1:n), 'yo'], [1, 2]))
    if (len(r2) /= 2 .or. size(r2, 1) /= 2 .or. size(r2, 2) /= 1) error stop 18
    if (r2(1, 1) /= 'hi' .or. r2(2, 1) /= 'yo') error stop 19

    call check(n, ['ab', 'cd'])
    call assumed_len(['xyz', 'abc'])

    print *, "OK"

contains

    subroutine assumed_len(c)
        character(len=*), intent(in) :: c(:)
        character(len=:), allocatable :: t
        t = maxval(c)
        if (len(t) /= 3 .or. t /= 'xyz') error stop 20
        t = minval(c)
        if (len(t) /= 3 .or. t /= 'abc') error stop 21
    end subroutine assumed_len

    subroutine check(m, a)
        integer, intent(in) :: m
        character(len=m), intent(in) :: a(:)
        character(len=:), allocatable :: t(:)
        t = pack(a, [.false., .true.])
        if (len(t) /= 2 .or. size(t) /= 1) error stop 22
        if (t(1) /= 'cd') error stop 23
    end subroutine check

    integer function nxt()
        k = k + 1
        nxt = k
    end function nxt

end program array_constructor_char_len_04
