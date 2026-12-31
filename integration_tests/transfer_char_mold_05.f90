! TRANSFER whose MOLD is an argument or the result of a BIND(C) procedure: a C
! character, or an array of them (#22386).
module transfer_char_mold_05_mod
    use iso_c_binding, only: c_char, c_int, c_int8_t, c_int32_t, c_null_char
    implicit none
contains

    ! The size of the result is only known at run time
    subroutine from_text(a) bind(c)
        character(kind=c_char), intent(out) :: a(3)
        character(5) :: text
        text = "abc"
        a = transfer(trim(text), a)
    end subroutine

    subroutine from_text_with_size(a, n) bind(c)
        integer(c_int), intent(in), value :: n
        character(kind=c_char), intent(out) :: a(n)
        character(10) :: text
        text = "hello"
        a = transfer(trim(text) // c_null_char, a, size(a))
    end subroutine

    subroutine from_integers(a, n) bind(c)
        integer(c_int), intent(in), value :: n
        character(kind=c_char), intent(out) :: a(4*n)
        integer(c_int32_t) :: numbers(n)
        integer :: k
        numbers = [(1234567*k, k = 1, n)]
        a = transfer(numbers, a)
        if (any(transfer(a, numbers) /= numbers)) error stop 1
    end subroutine

    subroutine to_scalar(c, code) bind(c)
        character(kind=c_char), intent(out) :: c
        integer(c_int8_t), intent(in), value :: code
        c = transfer(code, c)
    end subroutine

    function to_result(code) bind(c) result(c)
        integer(c_int8_t), intent(in), value :: code
        character(kind=c_char) :: c
        c = transfer(code, c)
    end function

    ! The result in an expression, and assigned to variables of this procedure
    subroutine in_expression(a, c) bind(c)
        character(kind=c_char), intent(in) :: a(3), c
        character(5) :: text
        character :: b(3)
        character, allocatable :: d(:)
        text = "xyz"
        if (size(transfer(trim(text), a)) /= 3) error stop 2
        if (any(transfer(trim(text), a) /= ["x", "y", "z"])) error stop 3
        b = transfer(trim(text), a)
        if (any(b /= ["x", "y", "z"])) error stop 4
        allocate(d(3))
        d = transfer(trim(text), a)
        if (any(d /= ["x", "y", "z"])) error stop 5
        if (transfer(iachar("x", c_int8_t), c) // "y" /= "xy") error stop 6
        if (any(a /= ["a", "b", "c"]) .or. c /= "k") error stop 7
    end subroutine

end module

program transfer_char_mold_05
    use transfer_char_mold_05_mod
    implicit none
    character(kind=c_char) :: a(3), b(6), d(12), c
    call from_text(a)
    if (any(a /= ["a", "b", "c"])) error stop 8
    call from_text_with_size(b, 6_c_int)
    if (any(b /= ["h", "e", "l", "l", "o", c_null_char])) error stop 9
    call from_integers(d, 3_c_int)
    call to_scalar(c, iachar("k", c_int8_t))
    if (c /= "k") error stop 10
    if (to_result(iachar("m", c_int8_t)) /= "m") error stop 11
    if (transfer(iachar("n", c_int8_t), to_result(1_c_int8_t)) /= "n") error stop 12
    call in_expression(a, c)
    print *, "ok"
end program
