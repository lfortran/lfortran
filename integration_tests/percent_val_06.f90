! An ordinary argument of another type than the dummy argument, next to an
! address passed with %VAL(address), is accepted as in a call without %VAL.
! The definitions are in the same file.
program percent_val_06
    use iso_c_binding, only: c_loc, c_intptr_t
    implicit none
    integer, target :: numbers(3)
    integer :: bits(2)
    integer(c_intptr_t) :: p
    integer, external :: pick
    external :: store

    numbers = [5, 6, 7]
    bits = transfer([2.0, 3.0], bits)
    p = transfer(c_loc(numbers), p)

    if (pick(numbers, bits) /= 7) error stop
    if (pick(%val(p), bits) /= 7) error stop

    call store(%val(p), bits)
    if (any(numbers /= [2, 3, 7])) error stop
    if (any(transfer(bits, [0.0]) /= [3.0, 2.0])) error stop
    call store(numbers, bits)
    if (any(numbers /= [3, 2, 7])) error stop
    print *, "ok"
end program

! The element of `list` that the last of the reals selects
integer function pick(list, x)
    implicit none
    integer :: list(*)
    real :: x(*)
    pick = list(nint(x(2)))
end function

! Stores the reals in `list` and exchanges them
subroutine store(list, x)
    implicit none
    integer :: list(*)
    real :: x(*), first
    list(1:2) = nint(x(1:2))
    first = x(1)
    x(1) = x(2)
    x(2) = first
end subroutine
