program equivalence_character_01
    use equivalence_character_01_m
    implicit none
    call check_private()
    call check_public()
    call check_local()
    call check_saved(1)
    call check_saved(2)
    print *, "ok"
contains
    subroutine check_public()
        names = ['first   ', 'second  ', 'third   ']
        if (values(2) /= transfer('second  ', 1.d0)) error stop 11
        if (words(5) /= transfer('thir', 1)) error stop 12
        words(3:4) = transfer('ABCDEFGH', 1, 2)
        if (names(2) /= 'ABCDEFGH') error stop 13
        first = transfer('1234', 1)
        if (names(1) /= '1234t   ') error stop 14
        call set(names(3))
        if (names(3) /= 'set' .or. names(2) /= 'ABCDEFGH') error stop 15

        codes = 0
        text = 'abcdefghij'
        if (codes(1) /= 0) error stop 16
        if (codes(2) /= transfer('abcd', 1)) error stop 17
        codes(3) = transfer('WXYZ', 1)
        if (text /= 'abcdWXYZij') error stop 18

        itag = transfer('tag!', 1)
        if (tag /= 'tag!') error stop 19
        tag(2:3) = '--'
        if (itag /= transfer('t--!', 1)) error stop 20

        if (greeting(1) // greeting(2) /= 'Hello, w') error stop 21
        if (igreeting(2) /= transfer('o, w', 1)) error stop 22

        whole = 'abcdefghijkl'
        if (parts(1) /= 'abcd' .or. parts(3) /= 'ijkl') error stop 23
        parts(2) = 'zz'
        if (whole /= 'abcdzz  ijkl') error stop 24
    end subroutine

    subroutine set(s)
        character(*), intent(out) :: s
        s = 'set'
    end subroutine

    subroutine check_local()
        character(4) :: h(3)
        real(8) :: r(3)
        character(4) :: key
        integer :: ikey
        equivalence (h(1), r(1)), (key, ikey)
        r = [1.d0, 2.d0, 3.d0]
        h(1) = 'zz'
        if (any(r(2:3) /= [2.d0, 3.d0])) error stop 31
        if (r(1) == 1) error stop 32
        r(1) = 1
        if (r(1) /= 1) error stop 33
        h(3) = 'abcd'
        if (r(2) == 2 .or. h(3) /= 'abcd') error stop 34
        key = 'key'
        if (ikey /= transfer('key ', 1)) error stop 35
    end subroutine

    subroutine check_saved(n)
        integer, intent(in) :: n
        character(4), save :: h(9)
        real(8), save :: r(9)
        integer :: i
        equivalence (h(1), r(1))
        if (n == 1) then
            do i = 1, 9
                r(i) = i
            end do
            h(1) = 'zz'
        else
            if (h(1) /= 'zz') error stop 41
            do i = 2, 9
                if (r(i) /= i) error stop 42
            end do
        end if
    end subroutine
end program
