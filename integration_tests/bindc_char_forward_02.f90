! A bind(c) explicit-shape character(c_char) array dummy with runtime extent
! s(n) forwarded to non-bind(c) explicit-shape, assumed-size, assumed-shape,
! and intent(out)/intent(inout) character array dummies.
module bindc_char_forward_02_m
    use, intrinsic :: iso_c_binding, only: c_char, c_int
    implicit none
contains

    subroutine c_to_f_string(c_str, c_len, f_str)
        integer(c_int), intent(in) :: c_len
        character(kind=c_char), intent(in) :: c_str(c_len)
        character(len=:), allocatable, intent(out) :: f_str
        integer :: i
        if (size(c_str) /= c_len) error stop 1
        allocate(character(len=c_len) :: f_str)
        do i = 1, c_len
            f_str(i:i) = c_str(i)
        end do
    end subroutine

    subroutine check_assumed_size(b, n)
        character(*), intent(in) :: b(*)
        integer(c_int), intent(in) :: n
        if (len(b) /= 1) error stop 2
        if (b(1) /= 'h' .or. b(n) /= 'o') error stop 3
    end subroutine

    subroutine check_assumed_shape(b, n)
        character(*), intent(in) :: b(:)
        integer(c_int), intent(in) :: n
        if (size(b) /= n .or. len(b) /= 1) error stop 4
        if (b(1) /= 'h' .or. b(n) /= 'o') error stop 5
    end subroutine

    subroutine upcase(cs, n)
        integer(c_int), intent(in) :: n
        character(kind=c_char), intent(inout) :: cs(n)
        integer :: i
        do i = 1, n
            cs(i) = achar(iachar(cs(i)) - 32)
        end do
    end subroutine

    subroutine entry_read(c_text, c_len) bind(c, name="bindc_char_forward_02_read")
        integer(c_int), intent(in), value :: c_len
        character(kind=c_char), intent(in) :: c_text(c_len)
        character(len=:), allocatable :: f_str

        if (size(c_text) /= c_len) error stop 6
        if (lbound(c_text, 1) /= 1 .or. ubound(c_text, 1) /= c_len) error stop 7
        if (c_text(1) /= 'h' .or. c_text(c_len) /= 'o') error stop 8

        call c_to_f_string(c_text, c_len, f_str)
        if (f_str /= "hello") error stop 9

        call check_assumed_size(c_text, c_len)
        call check_assumed_shape(c_text, c_len)
    end subroutine

    subroutine entry_mutate(c_text, c_len) bind(c, name="bindc_char_forward_02_mutate")
        integer(c_int), intent(in), value :: c_len
        character(kind=c_char), intent(inout) :: c_text(c_len)

        call upcase(c_text, c_len)
    end subroutine

end module

program bindc_char_forward_02
    use, intrinsic :: iso_c_binding, only: c_char, c_int
    use bindc_char_forward_02_m, only: entry_read, entry_mutate
    implicit none

    character(kind=c_char) :: buf(5)
    character(kind=c_char), allocatable :: dyn_buf(:)

    buf = ['h', 'e', 'l', 'l', 'o']
    call entry_read(buf, 5_c_int)

    call entry_mutate(buf, 5_c_int)
    if (buf(1) /= 'H' .or. buf(5) /= 'O') error stop 10

    allocate(dyn_buf(5))
    dyn_buf = ['h', 'e', 'l', 'l', 'o']
    call entry_read(dyn_buf, 5_c_int)
    call entry_mutate(dyn_buf, 5_c_int)
    if (dyn_buf(1) /= 'H' .or. dyn_buf(5) /= 'O') error stop 11
    deallocate(dyn_buf)

    print *, "ok"
end program
