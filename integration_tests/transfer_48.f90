! transfer of an allocatable, section or component array to a scalar mold or with a size argument
module transfer_48_m
    implicit none
    type :: transfer_48_t
        integer(4), allocatable :: v(:)
        integer(4), pointer :: p(:) => null()
    end type
contains
    subroutine from_dummy(hd, k)
        type(transfer_48_t), intent(in) :: hd
        integer(8), intent(out) :: k
        k = transfer(hd%v, k)
    end subroutine
end module

program transfer_48
    use transfer_48_m
    implicit none
    integer(4), target :: codes(5)
    integer(4), allocatable :: a(:)
    character(4) :: w3(3), words(3)
    character(2) :: s3(3)
    character(8) :: buf
    type(transfer_48_t) :: x
    integer(8) :: k
    codes = [1684234849, 1751606885, 1818978921, 1886350957, 1953722993]

    allocate(a(2))
    a = codes(1:2)
    buf = transfer(a, buf)
    if (buf /= "abcdefgh") error stop 1

    w3 = transfer(codes(1:5:2), w3, 3)
    if (any(w3 /= ["abcd", "ijkl", "qrst"])) error stop 2

    s3 = transfer(codes(1:5:2), s3, 3)
    if (any(s3 /= ["ab", "cd", "ij"])) error stop 3

    words = "...."
    words(1:2) = transfer(codes(2:3), words, 2)
    if (any(words /= ["efgh", "ijkl", "...."])) error stop 4

    allocate(x%v(2))
    x%v = codes(1:2)
    x%p => codes(1:2)
    k = transfer(x%v, k)
    if (k /= 7523094288207667809_8) error stop 5
    buf = transfer(x%v, buf)
    if (buf /= "abcdefgh") error stop 7
    if (transfer(x%p, 0_8) /= 7523094288207667809_8) error stop 8
    k = 0
    call from_dummy(x, k)
    if (k /= 7523094288207667809_8) error stop 9
    print *, buf, w3, s3, words, k
end program
