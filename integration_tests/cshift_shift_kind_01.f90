! cshift with a shift whose kind is not the array index kind (#13509)
program cshift_shift_kind_01
    implicit none
    integer :: a(4), b(4), m(2,3), r(2,3)
    integer(1) :: s1, v1(3)
    integer(2) :: s2, v2(2)
    integer(4) :: s4
    integer(8) :: s8, v8(3)

    a = [10, 20, 30, 40]
    s1 = 1
    b = cshift(a, s1)
    if (any(b /= [20, 30, 40, 10])) error stop 1
    s2 = -1
    b = cshift(a, s2)
    if (any(b /= [40, 10, 20, 30])) error stop 2
    s4 = 2
    b = cshift(a, s4, 1)
    if (any(b /= [30, 40, 10, 20])) error stop 3
    s8 = 3
    b = cshift(a, s8, dim=1_8)
    if (any(b /= [40, 10, 20, 30])) error stop 4
    b = cshift(a, 1_8)
    if (any(b /= [20, 30, 40, 10])) error stop 5
    b = cshift(a, -1_1)
    if (any(b /= [40, 10, 20, 30])) error stop 6

    m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    s8 = 1
    r = cshift(m, s8, dim=2)
    if (any(reshape(r, [6]) /= [3, 4, 5, 6, 1, 2])) error stop 7
    v1 = [1_1, -1_1, 0_1]
    r = cshift(m, v1)
    if (any(reshape(r, [6]) /= [2, 1, 4, 3, 5, 6])) error stop 8
    v2 = [1_2, -1_2]
    r = cshift(m, v2, dim=2)
    if (any(reshape(r, [6]) /= [3, 6, 5, 2, 1, 4])) error stop 9
    v8 = [1_8, -1_8, 0_8]
    r = cshift(m, v8, 1)
    if (any(reshape(r, [6]) /= [2, 1, 4, 3, 5, 6])) error stop 10

    call check_dummy(a, 1_8)
    print *, "ok"

contains

    subroutine check_dummy(x, s)
        integer, intent(in) :: x(:)
        integer(8), intent(in) :: s
        if (any(cshift(x, s) /= [20, 30, 40, 10])) error stop 11
        if (any(cshift(x, -s) /= [40, 10, 20, 30])) error stop 12
    end subroutine

end program
