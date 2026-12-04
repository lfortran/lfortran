! Array sections of bind(c) character(c_char) dummy arrays (issues #17155
! and #14209)
module bindc_char_dummy_section_01_m
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    implicit none
contains

    subroutine check(b, s)
        character(*), intent(in) :: b(:)
        character(*), intent(in) :: s
        integer :: i
        if (size(b) /= len(s)) error stop 1
        do i = 1, size(b)
            if (b(i) /= s(i:i)) error stop 2
        end do
    end subroutine

    subroutine check2(b, s)
        character(*), intent(in) :: b(2)
        character(*), intent(in) :: s
        if (len(b) /= 1) error stop 3
        if (b(1) /= s(1:1) .or. b(2) /= s(2:2)) error stop 4
    end subroutine

    subroutine set_z(b)
        character(*), intent(inout) :: b(:)
        b = 'z'
    end subroutine

    ! The string conversion of PSBLAS (psb_stringf2c)
    subroutine f2c(fstring, cstring) bind(c)
        character(kind=c_char), intent(in) :: fstring(2)
        character(kind=c_char), intent(out) :: cstring(*)
        cstring(1) = fstring(1)
        cstring(2) = fstring(2)
        cstring(3) = c_null_char
    end subroutine

    subroutine assumed_size(c) bind(c, name="bindc_char_dummy_section_01_as")
        character(kind=c_char), intent(inout) :: c(*)
        character(kind=c_char) :: d(4)
        character(len=4) :: line
        c(2:3) = 'h'
        call check(c(1:4), 'xhhx')
        c(2:3) = c(1)
        call check(c(1:4), 'xxxx')
        c(1:4) = ['a', 'b', 'c', 'd']
        call check(c(1:4:2), 'ac')
        call check(c(4:1:-1), 'dcba')
        call check2(c(2:3), 'bc')
        if (any(c(1:2) /= ['a', 'b'])) error stop 5
        if (size(c(2:4)) /= 3 .or. len(c(2:3)) /= 1) error stop 6
        d = c(1:4)
        if (d(1) /= 'a' .or. d(4) /= 'd') error stop 7
        write(line, '(4a)') c(1:4)
        if (line /= 'abcd') error stop 8
        print *, c(1:4)
        c(1:2) = c(3:4)
        call check(c(1:4), 'cdcd')
        call set_z(c(2:4:2))
        call check(c(1:4), 'czcz')
        call f2c(['h', 'i'], c(2:4))
        call check(c(1:2), 'ch')
        if (c(3) /= 'i' .or. c(4) /= c_null_char) error stop 9
    end subroutine

    subroutine explicit_shape(c) bind(c, name="bindc_char_dummy_section_01_es")
        character(kind=c_char), intent(inout) :: c(4)
        c(2:3) = 'h'
        call check(c(:), 'xhhx')
        call check2(c(1:2), 'xh')
    end subroutine

    subroutine runtime_shape(c, n) bind(c, name="bindc_char_dummy_section_01_rs")
        integer(c_int), value :: n
        character(kind=c_char), intent(inout) :: c(n)
        c(2:n) = 'h'
        call check(c(1:n), 'xhhh')
    end subroutine

    subroutine rank2(c) bind(c, name="bindc_char_dummy_section_01_r2")
        character(kind=c_char), intent(inout) :: c(2, *)
        c(2, 1:2) = 'q'
        call check(c(1:2, 1), 'xq')
        call check(c(2, 1:2), 'qq')
    end subroutine

end module

program bindc_char_dummy_section_01
    use, intrinsic :: iso_c_binding, only: c_char, c_null_char
    use bindc_char_dummy_section_01_m, only: assumed_size, explicit_shape, &
        runtime_shape, rank2
    implicit none
    character(kind=c_char) :: b(4)

    b = 'x'
    call assumed_size(b)
    if (b(1) /= 'c' .or. b(2) /= 'h' .or. b(3) /= 'i') error stop 10
    if (b(4) /= c_null_char) error stop 11

    b = 'x'
    call explicit_shape(b)
    if (any(b /= ['x', 'h', 'h', 'x'])) error stop 12

    b = 'x'
    call runtime_shape(b, 4)
    if (any(b /= ['x', 'h', 'h', 'h'])) error stop 13

    b = 'x'
    call rank2(b)
    if (any(b /= ['x', 'q', 'x', 'q'])) error stop 14
end program
