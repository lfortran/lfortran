! transfer of an integer array to a character array mold of another element size
program transfer_47
    implicit none
    integer(4), target :: codes(5)
    integer(4), pointer :: p(:)
    character(2) :: h6(6)
    character(8) :: d2(2)
    character(4), target :: w(5)
    character(4), pointer :: cp(:)
    codes = [1684234849, 1751606885, 1818978921, 1886350957, 1953722993]

    h6 = transfer(codes(1:5:2), h6)
    if (any(h6 /= ["ab", "cd", "ij", "kl", "qr", "st"])) error stop 1

    p => codes(1:5:2)
    call strided(p, h6)
    if (any(h6 /= ["ab", "cd", "ij", "kl", "qr", "st"])) error stop 2

    d2 = transfer(codes(1:4), d2)
    if (d2(1) /= "abcdefgh") error stop 3
    if (d2(2) /= "ijklmnop") error stop 4

    w = ["abcd", "efgh", "ijkl", "mnop", "qrst"]
    cp => w(1:5:2)
    call from_chars(cp, h6)
    if (any(h6 /= ["ab", "cd", "ij", "kl", "qr", "st"])) error stop 5
    print *, h6, d2
contains
    subroutine strided(c, h)
        integer(4), pointer, intent(in) :: c(:)
        character(2), intent(out) :: h(6)
        h = transfer(c, h)
    end subroutine
    subroutine from_chars(c, h)
        character(4), pointer, intent(in) :: c(:)
        character(2), intent(out) :: h(6)
        h = transfer(c, h)
    end subroutine
end program
