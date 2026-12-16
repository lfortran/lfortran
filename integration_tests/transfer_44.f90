! transfer of an integer array section to a character array mold (#17266)
program transfer_44
    implicit none
    integer(4) :: codes(5)
    character(4) :: words(3), w2(2)
    codes = [1684234849, 1751606885, 1818978921, 1886350957, 1953722993]

    words = transfer(codes(1:5:2), words)
    if (words(1) /= "abcd") error stop 1
    if (words(2) /= "ijkl") error stop 2
    if (words(3) /= "qrst") error stop 3

    w2 = transfer(codes(2:3), w2)
    if (w2(1) /= "efgh") error stop 4
    if (w2(2) /= "ijkl") error stop 5

    w2 = transfer(codes(4:2:-2), w2)
    if (w2(1) /= "mnop") error stop 6
    if (w2(2) /= "efgh") error stop 7

    if (size(transfer(codes(1:5:2), words)) /= 3) error stop 8
    if (any(transfer(codes(1:5:2), words) /= ["abcd", "ijkl", "qrst"])) error stop 9
    print *, words, w2
end program
