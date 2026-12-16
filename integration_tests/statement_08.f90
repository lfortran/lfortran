program statement_08
    implicit none
    integer :: i
    character(1) :: f1
    character(len=4) :: fpad, fcat, res
    character(len=2) :: ftrunc
    character(len=3) :: s
    character(len=4) :: buf

    f1(i) = char(i + 96)
    fpad(i) = char(i + 96)
    ftrunc(i) = 'abc' // char(i + 96)
    fcat(s, i) = s // char(i + 96)

    if (f1(1) /= 'a') error stop
    if (f1(3) /= 'c') error stop

    if (len(fpad(2)) /= 4) error stop
    if (fpad(2) /= 'b   ') error stop

    if (len(ftrunc(4)) /= 2) error stop
    if (ftrunc(4) /= 'ab') error stop

    res = fcat('xyz', 1)
    if (res /= 'xyza') error stop

    buf = 'abcd'
    buf(2:3) = 'xy'
    if (buf /= 'axyd') error stop

    call test_sub(5)
contains
    subroutine test_sub(k)
        integer, intent(in) :: k
        integer :: j
        character*2 :: pair
        pair(j) = char(j + 96) // char(j + 97)
        if (pair(k) /= 'ef') error stop
    end subroutine test_sub
end program statement_08
