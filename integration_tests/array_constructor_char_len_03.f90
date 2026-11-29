program array_constructor_char_len_03
    ! Without a type-spec, the elements of an array constructor have the
    ! length of its first element, here the length of trim(word) or of a
    ! concatenation with it
    implicit none
    integer, parameter :: ucs4 = selected_char_kind('ISO_10646')
    character(len=5) :: word
    character(len=5), parameter :: pword = 'hi'
    character(len=3) :: parts(2)
    character(len=16) :: line
    character(len=10) :: base, sfx
    character(len=5) :: lines(2)
    character(kind=ucs4, len=6) :: w4
    character(len=:), allocatable :: d(:)
    character(len=4) :: p4(2)
    integer :: i, k

    word = 'hi'

    parts = [trim(word), 'yo'] // '!'
    if (parts(1) /= 'hi!') error stop 1
    if (parts(2) /= 'yo!') error stop 2

    if (len([trim(word), 'yo']) /= 2) error stop 3
    if (.not. ok([trim(word), 'yo'], 2, ['hi', 'yo'])) error stop 4

    write (line, '(a,"|",a)') [trim(word), 'yo']
    if (line /= 'hi|yo') error stop 5

    if (len([trim(pword), 'yo']) /= 2) error stop 6
    parts = [trim(pword), 'yo'] // '!'
    if (parts(1) /= 'hi!' .or. parts(2) /= 'yo!') error stop 7

    ! The first element is a concatenation with trim
    base = 'run'
    sfx = 'end'
    if (.not. ok([trim(base)//'_x', trim(base)//'_y'], 5, ['run_x', 'run_y'])) error stop 8

    if (len([trim(word)//'!', 'yo!']) /= 3) error stop 9
    parts = [trim(word)//'!', 'yo!']
    if (parts(1) /= 'hi!' .or. parts(2) /= 'yo!') error stop 10

    if (.not. ok([trim(base)//'_'//trim(sfx), 'abc_def'], 7, &
            ['run_end', 'abc_def'])) error stop 11

    w4 = ucs4_'xyz'
    if (len([trim(w4)//ucs4_'!', ucs4_'abcd']) /= 4) error stop 12

    ! The constructor is passed to array intrinsics
    if (.not. ok(pack([trim(word), 'yo'], [.false., .true.]), 2, ['yo'])) error stop 13
    if (.not. ok(cshift([trim(word)//'!', 'yo!'], 1), 3, ['yo!', 'hi!'])) error stop 14
    if (maxval([trim(word)//'!', 'yo!']) /= 'yo!') error stop 15

    ! In an implied-do loop, the length of the elements may depend on the
    ! loop variable
    lines = ['ab   ', 'cd   ']
    if (.not. same([([trim(lines(i)), 'yo'], i = 1, 2)], &
            ['ab', 'yo', 'cd', 'yo'])) error stop 16

    ! A function called in the first element is called once
    allocate(character(len=3) :: d(2))
    d = ['ab ', 'cde']
    k = 0
    if (.not. ok([d(nxt()), 'xyz'], 3, ['ab ', 'xyz'])) error stop 17
    if (k /= 1) error stop 18
    k = 0
    p4 = [d(nxt()), 'xyz']
    if (k /= 1) error stop 19
    if (p4(1) /= 'ab' .or. p4(2) /= 'xyz') error stop 20

    print *, "OK"

contains

    ! `a` has length `n` and the values `x`
    logical function ok(a, n, x)
        character(len=*), intent(in) :: a(:), x(:)
        integer, intent(in) :: n
        ok = len(a) == n .and. same(a, x)
    end function ok

    logical function same(a, x)
        character(len=*), intent(in) :: a(:), x(:)
        same = size(a) == size(x)
        if (same) same = all(a == x)
    end function same

    integer function nxt()
        k = k + 1
        nxt = k
    end function nxt

end program array_constructor_char_len_03
