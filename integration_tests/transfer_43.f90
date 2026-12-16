! transfer of one array element to one element of another type of the same size
module transfer_43_m
    implicit none
contains
    subroutine to_words(c, words)
        integer(4), intent(in) :: c(:)
        character(4), intent(out) :: words(:)
        character(4) :: w(3)
        w = transfer(c, w)
        words = w
    end subroutine

    subroutine to_words_len(c, q, n)
        integer, intent(in) :: n
        integer(4), intent(in) :: c(:)
        character(n), intent(inout) :: q(:)
        integer :: j
        do j = 1, size(q)
            q(j) = transfer(c(j), q(j))
        end do
    end subroutine
end module

program transfer_43
    use transfer_43_m, only: to_words, to_words_len
    implicit none
    integer(4) :: codes(5)
    character(4) :: words(3), w(3)
    complex(4) :: z(2)
    integer(8) :: k(2)
    complex(4) :: zc
    integer(4) :: h3(3), h2(2)
    codes = [1684234849, 1751606885, 1818978921, 1886350957, 1953722993]

    call to_words(codes(1:5:2), words)
    if (words(1) /= "abcd") error stop 1
    if (words(2) /= "ijkl") error stop 2
    if (words(3) /= "qrst") error stop 3

    w = "...."
    w(2) = transfer(codes(2), w(2))
    if (w(1) /= "....") error stop 4
    if (w(2) /= "efgh") error stop 5
    if (w(3) /= "....") error stop 6

    z = [(1.0, 2.0), (3.0, 4.0)]
    k = transfer(z, k)
    if (k(1) /= 4611686019492741120_8) error stop 7
    if (k(2) /= 4647714816524288000_8) error stop 8

    zc = cmplx(transfer(11, 1.0), transfer(22, 1.0))
    h3 = 0
    h3(2) = transfer(zc, h3(2))
    if (any(h3 /= [0, 11, 0])) error stop 9
    h2 = transfer(zc, h2)
    if (any(h2 /= [11, 22])) error stop 10

    call to_words_len(codes(1:3), w, 4)
    if (any(w /= ["abcd", "efgh", "ijkl"])) error stop 11
    print *, words, w, k, h3
end program
