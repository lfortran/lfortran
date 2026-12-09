module bindc_char_array_01_mod
    use, intrinsic :: iso_c_binding, only: c_char, c_int
    implicit none
contains
    subroutine take_c_chars(buf, n, first_code) bind(C)
        integer(c_int), value :: n
        character(kind=c_char), intent(in) :: buf(n)
        integer(c_int), intent(out) :: first_code
        first_code = iachar(buf(1)) + iachar(buf(n))
    end subroutine

    subroutine call_with_assumed_len(s, code)
        character(len=*), intent(in) :: s
        integer(c_int), intent(out) :: code
        call take_c_chars(s, int(len(s), c_int), code)
    end subroutine
end module

program bindc_char_array_01
    use, intrinsic :: iso_c_binding, only: c_int
    use bindc_char_array_01_mod, only: call_with_assumed_len
    implicit none
    integer(c_int) :: code
    call call_with_assumed_len("hello", code)
    if (code /= iachar('h') + iachar('o')) error stop 1
    print *, "ok"
end program
