module intrinsics_repeat_mixed_kinds_01_mod
    implicit none
    integer, parameter :: ucs4 = selected_char_kind('ISO_10646')
    type :: glyph_holder
        character(len=:, kind=ucs4), allocatable :: glyph
    contains
        procedure :: repeat_glyph
    end type glyph_holder
contains
    pure function repeat_glyph(self, n) result(cells)
        class(glyph_holder), intent(in) :: self
        integer, intent(in) :: n
        character(len=:, kind=ucs4), allocatable :: cells
        cells = repeat(self%glyph, n)
    end function repeat_glyph

    pure function repeat_ascii(w) result(res)
        integer, intent(in) :: w
        character(len=4) :: res
        character(len=16) :: buf
        buf = repeat('*', w)
        res = buf(1:4)
    end function repeat_ascii
end module intrinsics_repeat_mixed_kinds_01_mod

program intrinsics_repeat_mixed_kinds_01
    use, intrinsic :: iso_fortran_env, only: int8
    use intrinsics_repeat_mixed_kinds_01_mod, only: glyph_holder, repeat_ascii, ucs4
    implicit none
    integer :: n, i
    integer(kind=int8) :: i08
    character(len=4, kind=1) :: c1, c2
    character(len=4, kind=ucs4) :: d1, d2
    character(len=:, kind=ucs4), allocatable :: u
    type(glyph_holder) :: holder

    n = 4
    i08 = 4_int8

    ! Mixed character kinds with default integer count (also exercises cache reuse)
    c1 = repeat('A', n)
    c2 = repeat('B', n)
    d1 = repeat(ucs4_'A', n)
    d2 = repeat(ucs4_'B', n)
    if (c1 /= 'AAAA') error stop
    if (c2 /= 'BBBB') error stop
    if (d1 /= ucs4_'AAAA') error stop
    if (d2 /= ucs4_'BBBB') error stop

    ! Mixed character kinds with integer(int8) count
    c1 = repeat('X', len08(c1))
    d1 = repeat(ucs4_'X', i08)
    if (c1 /= 'XXXX') error stop
    if (d1 /= ucs4_'XXXX') error stop

    ! Module procedures using both default and UCS4 character kinds
    holder%glyph = ucs4_'-'
    u = holder%repeat_glyph(4)
    if (len(u) /= 4) error stop
    do i = 1, len(u)
        if (ichar(u(i:i)) /= ichar(ucs4_'-')) error stop
    end do
    if (repeat_ascii(4) /= '****') error stop
contains
    integer(kind=int8) function len08(x)
        character(len=*), intent(in) :: x
        len08 = int(len(x), kind=int8)
    end function len08
end program intrinsics_repeat_mixed_kinds_01
