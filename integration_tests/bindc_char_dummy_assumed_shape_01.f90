! An explicit-shape bind(c) c_char dummy array passed whole to a
! non-bind(c) assumed-shape character dummy: the callee sees the shape, the
! element length and the characters, and its writes reach the caller.
module bindc_char_dummy_assumed_shape_01_m
    use iso_c_binding, only: c_char
    implicit none
contains

    subroutine set_default(c)
        character :: c(:)
        if (size(c) /= 4 .or. len(c) /= 1) error stop 1
        if (lbound(c, 1) /= 1 .or. ubound(c, 1) /= 4) error stop 2
        if (c(1) /= 'a' .or. c(2) /= 'b' .or. c(4) /= 'd') error stop 3
        if (c(3)(1:1) /= 'c') error stop 4
        c(2) = 'h'
    end subroutine

    subroutine set_star(c)
        character(*) :: c(:)
        if (size(c) /= 4 .or. len(c) /= 1) error stop 5
        if (c(1) /= 'a' .or. c(4) /= 'd') error stop 6
        if (any(c(1:3:2) /= ['a', 'c'])) error stop 7
        c(3) = 'i'
    end subroutine

    subroutine set_c_char(c)
        character(kind=c_char) :: c(:)
        integer :: i
        if (size(c) /= 4 .or. len(c) /= 1) error stop 8
        do i = 1, size(c)
            c(i) = achar(iachar(c(i)) - 32)
        end do
    end subroutine

    subroutine set_rank2(c)
        character :: c(:, :)
        if (size(c, 1) /= 2 .or. size(c, 2) /= 2) error stop 9
        if (len(c) /= 1) error stop 10
        if (c(1, 1) /= 'a' .or. c(2, 1) /= 'b') error stop 11
        if (c(1, 2) /= 'c' .or. c(2, 2) /= 'd') error stop 12
        c(2, 1) = 'x'
        c(1, 2) = 'y'
    end subroutine

    subroutine g_default(c) bind(c)
        character(kind=c_char) :: c(4)
        call set_default(c)
        if (c(2) /= 'h') error stop 13
    end subroutine

    subroutine g_star(c) bind(c)
        character(kind=c_char) :: c(4)
        call set_star(c)
    end subroutine

    subroutine g_c_char(c) bind(c)
        character(kind=c_char) :: c(4)
        call set_c_char(c)
    end subroutine

    subroutine g_rank2(c) bind(c)
        character(kind=c_char) :: c(2, 2)
        call set_rank2(c)
    end subroutine

end module

program bindc_char_dummy_assumed_shape_01
    use bindc_char_dummy_assumed_shape_01_m
    implicit none
    character :: b(4), b2(2, 2)

    b = ['a', 'b', 'c', 'd']
    call g_default(b)
    if (any(b /= ['a', 'h', 'c', 'd'])) error stop 14

    b = ['a', 'b', 'c', 'd']
    call g_star(b)
    if (any(b /= ['a', 'b', 'i', 'd'])) error stop 15

    b = ['a', 'b', 'c', 'd']
    call g_c_char(b)
    if (any(b /= ['A', 'B', 'C', 'D'])) error stop 16

    b2 = reshape(['a', 'b', 'c', 'd'], [2, 2])
    call g_rank2(b2)
    if (b2(1, 1) /= 'a' .or. b2(2, 1) /= 'x') error stop 17
    if (b2(1, 2) /= 'y' .or. b2(2, 2) /= 'd') error stop 18

    print *, "ok"
end program
