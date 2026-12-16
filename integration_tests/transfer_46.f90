! transfer of an allocatable, pointer, component or rank-2 array to an array mold (#17587)
module transfer_46_m
    implicit none
    type :: transfer_46_t
        integer(4), allocatable :: v(:)
    end type
contains
    subroutine rank2(c, h)
        integer(4), pointer, intent(in) :: c(:, :)
        integer(2), intent(out) :: h(8)
        h = transfer(c, h)
    end subroutine
end module

program transfer_46
    use transfer_46_m
    implicit none
    integer(4), target :: codes(5)
    integer(4), allocatable :: a(:)
    integer(4), pointer :: p(:)
    integer(4) :: m(2, 3)
    integer(4), target :: m2(3, 4)
    integer(4), pointer :: p2(:, :)
    integer(4), allocatable :: b(:)
    type(transfer_46_t) :: x
    integer(2) :: h8(8)
    integer :: i
    integer(2) :: h(4)
    character(4) :: w2(2), w3(3)
    codes = [1684234849, 1751606885, 1818978921, 1886350957, 1953722993]

    allocate(a(2))
    a = [65537, 131074]
    h = transfer(a, h)
    if (any(h /= [1_2, 1_2, 2_2, 2_2])) error stop 1

    a = codes(4:5)
    w2 = transfer(a, w2)
    if (w2(1) /= "mnop") error stop 2
    if (w2(2) /= "qrst") error stop 3

    p => codes(1:5:2)
    w3 = transfer(p, w3)
    if (w3(1) /= "abcd") error stop 4
    if (w3(2) /= "ijkl") error stop 5
    if (w3(3) /= "qrst") error stop 6
    if (size(transfer(p, w3)) /= 3) error stop 7

    m = reshape(codes([1, 2, 3, 4, 5, 1]), [2, 3])
    w3 = transfer(m(1, :), w3)
    if (w3(1) /= "abcd") error stop 8
    if (w3(2) /= "ijkl") error stop 9
    if (w3(3) /= "qrst") error stop 10

    allocate(x%v(2))
    x%v = codes(1:2)
    h = transfer(x%v, [0_2])
    if (any(h /= [25185_2, 25699_2, 26213_2, 26727_2])) error stop 11

    m2 = reshape([(i * 65537, i = 1, 12)], [3, 4])
    p2 => m2(1:3:2, 2:4:2)
    call rank2(p2, h8)
    if (any(h8 /= [4_2, 4_2, 6_2, 6_2, 10_2, 10_2, 12_2, 12_2])) error stop 12

    allocate(b(5:6))
    b = codes(1:2)
    h = transfer(b, h)
    if (any(h /= [25185_2, 25699_2, 26213_2, 26727_2])) error stop 13
    print *, h, w2, w3, h8
end program
