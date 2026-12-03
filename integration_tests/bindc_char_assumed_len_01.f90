module bindc_char_assumed_len_01_m
    use iso_c_binding, only: c_char
    implicit none
contains

    subroutine shape_dummy(s) bind(c)
        character(kind=c_char, len=*), intent(inout) :: s(:)
        character(len=3) :: t
        if (size(s) /= 2) error stop 1
        if (len(s) /= 3) error stop 2
        if (len(s(2)) /= 3) error stop 3
        if (s(1) /= 'abc') error stop 4
        if (s(2) /= 'def') error stop 5
        t = s(2)
        if (t /= 'def') error stop 6
        if (s(2)(2:3) /= 'ef') error stop 7
        s(1) = 'xyz'
        if (s(1) /= 'xyz') error stop 8
    end subroutine

    subroutine rank_dummy(s) bind(c)
        character(kind=c_char, len=*), intent(in) :: s(..)
        if (len(s) /= 4) error stop 11
        select rank (s)
        rank (1)
            if (size(s) /= 3) error stop 12
            if (len(s) /= 4) error stop 13
            if (s(1) /= 'ghij') error stop 14
            if (s(3) /= 'opqr') error stop 15
        rank default
            error stop 16
        end select
    end subroutine

    subroutine len1_dummy(s) bind(c)
        character(kind=c_char), intent(in) :: s(:)
        if (size(s) /= 2) error stop 31
        if (len(s) /= 1) error stop 32
        if (s(2) /= 'b') error stop 33
    end subroutine

end module

program bindc_char_assumed_len_01
    use bindc_char_assumed_len_01_m
    implicit none
    character(len=3) :: a(2)
    a = ['abc', 'def']
    call shape_dummy(a)
    if (a(1) /= 'xyz') error stop 21
    if (a(2) /= 'def') error stop 22
    call rank_dummy(['ghij', 'klmn', 'opqr'])
    call len1_dummy(['a', 'b'])
    print *, "ok"
end program
