! eoshift with a shift whose kind is not the array index kind (#13509)
program eoshift_shift_kind_01
    implicit none
    integer :: a(4), b(4), m(2,3), r(2,3)
    integer(1) :: s1, v1(3)
    integer(2) :: s2, v2(2)
    integer(4) :: s4
    integer(8) :: s8, v8(3)

    a = [10, 20, 30, 40]
    s1 = 1
    b = eoshift(a, s1)
    if (any(b /= [20, 30, 40, 0])) error stop 1
    s2 = -1
    b = eoshift(a, s2)
    if (any(b /= [0, 10, 20, 30])) error stop 2
    s4 = 2
    b = eoshift(a, s4, dim=1)
    if (any(b /= [30, 40, 0, 0])) error stop 3
    s8 = 3
    b = eoshift(a, s8, -1, dim=1_8)
    if (any(b /= [40, -1, -1, -1])) error stop 4
    b = eoshift(a, 1_8)
    if (any(b /= [20, 30, 40, 0])) error stop 5
    b = eoshift(a, -1_1)
    if (any(b /= [0, 10, 20, 30])) error stop 6

    m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    s8 = 1
    r = eoshift(m, s8, dim=2)
    if (any(reshape(r, [6]) /= [3, 4, 5, 6, 0, 0])) error stop 7
    v1 = [1_1, -1_1, 0_1]
    r = eoshift(m, v1)
    if (any(reshape(r, [6]) /= [2, 0, 0, 3, 5, 6])) error stop 8
    v2 = [1_2, -1_2]
    r = eoshift(m, v2, dim=2)
    if (any(reshape(r, [6]) /= [3, 0, 5, 2, 0, 4])) error stop 9
    v8 = [1_8, -1_8, 0_8]
    r = eoshift(m, v8, 9, 1)
    if (any(reshape(r, [6]) /= [2, 9, 9, 3, 5, 6])) error stop 10

    call check_dummy(a, 1_8)
    print *, "ok"

contains

    subroutine check_dummy(x, s)
        integer, intent(in) :: x(:)
        integer(8), intent(in) :: s
        if (any(eoshift(x, s) /= [20, 30, 40, 0])) error stop 11
        if (any(eoshift(x, -s) /= [0, 10, 20, 30])) error stop 12
    end subroutine

end program
