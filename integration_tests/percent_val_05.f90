! A character length passed with %VAL(length) is converted to the kind of the
! hidden length when the definition is in the same file, also when it does not
! fit into a register. GFortran passes the default integer as it is, which does
! not work on every platform, so this test is for LFortran only.
program percent_val_05
    use iso_c_binding, only: c_loc, c_intptr_t
    implicit none
    character(len=1), target :: word(6), other(4)
    integer(c_intptr_t) :: p, q
    integer :: n
    integer(2) :: short

    word = 'w'
    other = 'o'
    p = transfer(c_loc(word), p)
    q = transfer(c_loc(other), q)
    short = 3
    call sum_and_lengths(1, 2, 3, 4, 5, 6, 7, n, %val(p), %val(q), %val(6), %val(short))
    if (n /= 2863) error stop
    print *, "ok"
end program

subroutine sum_and_lengths(i1, i2, i3, i4, i5, i6, i7, n, text1, text2)
    implicit none
    integer :: i1, i2, i3, i4, i5, i6, i7, n
    character(len=*) :: text1, text2
    n = i1 + i2 + i3 + i4 + i5 + i6 + i7 + 100*len(text1) + 745*len(text2)
end subroutine
