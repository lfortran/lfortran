! transfer of a source that is not contiguous to a scalar mold: strided pointer, assumed-shape dummy, component of an array of derived type (#17608)
module transfer_49_m
    implicit none
    type :: transfer_49_t
        integer(2) :: a, b
    end type
contains
    subroutine scalar_molds(c, k, buf)
        integer(4), intent(in) :: c(:)
        integer(8), intent(out) :: k
        character(8), intent(out) :: buf
        k = transfer(c, k)
        buf = transfer(c, buf)
    end subroutine
end module

program transfer_49
    use transfer_49_m
    implicit none
    integer(4), target :: codes(5)
    integer(4), pointer :: p(:)
    type(transfer_49_t) :: x(2)
    integer(8) :: k
    integer(4) :: k4
    character(8) :: buf
    codes = [1684234849, 1751606885, 1818978921, 1886350957, 1953722993]

    p => codes(1:3:2)
    buf = transfer(p, buf)
    if (buf /= "abcdijkl") error stop 1
    k = transfer(p, k)
    if (k /= 7812454979492602465_8) error stop 2

    call scalar_molds(codes(1:3:2), k, buf)
    if (k /= 7812454979492602465_8) error stop 3
    if (buf /= "abcdijkl") error stop 4

    x(1) = transfer_49_t(1_2, 2_2)
    x(2) = transfer_49_t(3_2, 4_2)
    k4 = transfer(x%a, k4)
    if (k4 /= 196609) error stop 5

    print *, buf, k, k4
end program
