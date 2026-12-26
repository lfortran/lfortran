! The address of a character variable passed with %VAL(address) to a character
! dummy argument: the caller adds the lengths with %VAL(length) after all the
! other arguments. The definitions are in the same file.
module percent_val_04_mod
    use iso_c_binding, only: c_intptr_t, c_size_t
    implicit none
contains
    subroutine module_caller(address)
        integer(c_intptr_t), intent(in) :: address
        integer, external :: count_letter
        if (count_letter(%val(address), '-', %val(4_c_size_t)) /= 2) error stop
    end subroutine
end module

program percent_val_04
    use iso_c_binding, only: c_loc, c_intptr_t, c_size_t
    use percent_val_04_mod, only: module_caller
    implicit none
    character(len=1), target :: word(6), other(4)
    integer(c_intptr_t) :: p, q
    integer :: n
    integer, external :: count_letter

    word = ['b', 'a', 'n', 'a', 'n', 'a']
    other = ['p', 'e', 'a', 'r']
    p = transfer(c_loc(word), p)
    q = transfer(c_loc(other), q)

    call describe(%val(p), n, %val(6_c_size_t))
    if (n /= 6) error stop
    call describe(%val(q), n, %val(3_c_size_t))
    if (n /= 3) error stop
    if (other(1) /= 'P' .or. other(3) /= 'a') error stop

    ! Two addresses: the lengths have the order of the dummy arguments
    call copy_start(%val(p), %val(q), %val(6_c_size_t), %val(4_c_size_t))
    if (any(word /= ['P', 'e', 'a', 'r', '*', '*'])) error stop

    ! An ordinary character argument after the address
    call fill(%val(q), 'xy', %val(4_c_size_t))
    if (any(other /= ['x', 'y', 'x', 'y'])) error stop

    if (count_letter(%val(q), 'y', %val(4_c_size_t)) /= 2) error stop
    if (count_letter(%val(q), 'y', %val(3_c_size_t)) /= 1) error stop

    ! A constant length is not needed
    call first_two(%val(q), n)
    if (n /= 2) error stop
    if (other(1) /= '-' .or. other(2) /= '-' .or. other(3) /= 'x') error stop

    call module_caller(q)
    print *, "ok"
end program

subroutine describe(text, n)
    implicit none
    character(len=*) :: text
    integer :: n
    n = len(text)
    if (text(1:1) == 'p') text(1:1) = 'P'
end subroutine

subroutine copy_start(to, from)
    implicit none
    character(len=*) :: to, from
    to = from
    to(len(from) + 1:) = '**********'
end subroutine

subroutine fill(text, pattern)
    implicit none
    character(len=*) :: text, pattern
    integer :: i
    do i = 1, len(text), len(pattern)
        text(i:i + len(pattern) - 1) = pattern
    end do
end subroutine

integer function count_letter(text, letter)
    implicit none
    character(len=*) :: text, letter
    integer :: i
    count_letter = 0
    do i = 1, len(text)
        if (text(i:i) == letter) count_letter = count_letter + 1
    end do
end function

subroutine first_two(text, n)
    implicit none
    character(len=2) :: text
    integer :: n
    n = len(text)
    text = '--'
end subroutine
