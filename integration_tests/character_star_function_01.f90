! The length in the prefix of a character function. With the length *, the
! function takes the length of the result from the declaration in the caller.
character*(*) function before(k)
    implicit none
    integer k
    character(8) text
    text = 'abcdefgh'
    before = text(k:)
end function

program character_star_function_01
    implicit none
    character(3) before, after
    character(9) both
    character(6) with_kind
    character(4) unnamed_kind
    character(5) fixed, fixed_kind
    external before, after, with_kind, unnamed_kind, fixed, fixed_kind
    both = before(2) // after(1) // '|' // before(7)
    if (both /= "bcdabc|gh") error stop
    if (len(before(1)) /= 3) error stop
    if (with_kind(2) /= 'bcdefg') error stop
    if (unnamed_kind(2) /= 'bcde') error stop
    if (fixed(2) /= 'bcdef') error stop
    if (fixed_kind(2) /= 'bcdef') error stop
    call longer()
    call inside()
    print *, "ok"
end program

subroutine longer()
    implicit none
    character(7) before
    character(12) after, both
    external before, after
    if (before(1) /= 'abcdefg') error stop
    both = after(3)
    if (both /= 'cdefgh') error stop
end subroutine

subroutine inside()
    implicit none
    character(8) wrap
    character(5) name_length
    external wrap, name_length
    if (wrap('ab') /= '<ab#....') error stop
    if (name_length(10) /= '15') error stop
    call shorter()
end subroutine

subroutine shorter()
    implicit none
    character(2) wrap
    external wrap
    if (wrap('ab') /= '<a') error stop
end subroutine

character*(*) function after(k)
    implicit none
    integer k
    character(8) text
    text = 'abcdefgh'
    after = text(k:)
end function

! The result is read and defined in parts
character*(*) function wrap(s) result(r)
    implicit none
    character*(*) s
    integer i
    r = '<' // s // '>'
    if (len(r) > 4) r(4:4) = '#'
    do i = 1, len(r)
        if (r(i:i) == ' ') r(i:i) = '.'
    end do
    r = r(1:2) // r(3:)
end function

character*(*) function name_length(k)
    implicit none
    integer k
    write(name_length, '(i0)') len(name_length) + k
end function

character(len=*, kind=1) function with_kind(k)
    implicit none
    integer k
    character(8) text
    text = 'abcdefgh'
    with_kind = text(k:)
end function

character(*, 1) function unnamed_kind(k)
    implicit none
    integer k
    character(8) text
    text = 'abcdefgh'
    unnamed_kind = text(k:)
end function

character(5, 1) function fixed(k)
    implicit none
    integer k
    character(8) text
    text = 'abcdefgh'
    fixed = text(k:)
end function

character(5, kind=1) function fixed_kind(k)
    implicit none
    integer k
    character(8) text
    text = 'abcdefgh'
    fixed_kind = text(k:)
end function
