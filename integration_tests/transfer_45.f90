! transfer of a strided pointer array to an array mold of another element size
program transfer_45
    implicit none
    integer(4), target :: codes(5)
    integer(4), pointer :: p(:)
    integer(2) :: h3(6), h2(4)
    character(4), target :: w(5)
    character(4), pointer :: cp(:)
    codes = [65537, 131074, 196611, 262148, 327685]
    p => codes(1:5:2)
    call three(p, h3)
    if (any(h3 /= [1_2, 1_2, 3_2, 3_2, 5_2, 5_2])) error stop 1
    p => codes(4:2:-2)
    call two(p, h2)
    if (any(h2 /= [4_2, 4_2, 2_2, 2_2])) error stop 2

    w = ["abcd", "efgh", "ijkl", "mnop", "qrst"]
    cp => w(1:5:2)
    call from_chars(cp, h3)
    if (any(transfer(h3, codes(1:3)) /= [1684234849, 1818978921, 1953722993])) error stop 3
    print *, h3, h2
contains
    subroutine three(c, h)
        integer(4), pointer, intent(in) :: c(:)
        integer(2), intent(out) :: h(6)
        h = transfer(c, h)
    end subroutine
    subroutine two(c, h)
        integer(4), pointer, intent(in) :: c(:)
        integer(2), intent(out) :: h(4)
        h = transfer(c, h)
    end subroutine
    subroutine from_chars(c, h)
        character(4), pointer, intent(in) :: c(:)
        integer(2), intent(out) :: h(6)
        h = transfer(c, h)
    end subroutine
end program
