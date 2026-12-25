module vector_subscript_10_mod
    ! Array assignments whose operands cannot be read in place
    implicit none
    type :: t
        real(8), allocatable :: x(:)
        integer, allocatable :: idx(:)
    end type
    integer :: calls = 0
contains
    integer function next(k)
        integer, intent(in) :: k
        next = k + calls
        calls = calls + 1
    end function

    function other_result(x, idx) result(r1)
        real(8), intent(in) :: x(4)
        integer, intent(in) :: idx(4)
        real(8) :: r1(4), r2(4)
        r1 = x
        return
    entry same_result(x, idx) result(r2)
        ! r1 and r2 are the same variable
        r2 = x
        r2(1:4) = r1(idx) + r2(1:4)
    end function
end module

program vector_subscript_10
    use vector_subscript_10_mod
    implicit none
    type(t) :: s(3)
    real(8) :: x(6), a(3,5), b(3,3), r
    integer :: idx(3), long_idx(6), k(4), i

    a = reshape([(i*1.0d0, i=1, 15)], [3, 5])
    b = a(:,1:3)

    ! The results of array functions, assigned to selected elements
    idx = [1, 2, 6]
    long_idx = [3, 1, 2, 6, 5, 4]
    x = 0
    x(idx) = sum(a, dim=2)
    if (any(x /= [35, 40, 0, 0, 0, 45])) error stop 1
    x = 0
    x(long_idx(2:4)) = sum(a, dim=2)
    if (any(x /= [35, 40, 0, 0, 0, 45])) error stop 2
    x = 0
    x(idx) = matmul(b, [1.0d0, 0.0d0, 2.0d0])
    if (any(x /= [15, 18, 0, 0, 0, 21])) error stop 3
    x = 0
    x(idx) = maxval(a, dim=2)
    if (any(x /= [13, 14, 0, 0, 0, 15])) error stop 4
    x = 0
    x(idx) = cshift(a(:,1), 1)
    if (any(x /= [2, 3, 0, 0, 0, 1])) error stop 5

    ! The body defines a subscript in the mask
    do i = 1, 3
        allocate (s(i)%x(4), s(i)%idx(3))
        s(i)%x = i
        s(i)%idx = [1, 2, 3]
    end do
    k = [3, 2, 3, 3]
    where (s(k(2))%x == 2) k = 1
    if (any(k /= 1)) error stop 6

    ! The function in the base is not called for each element
    r = sum(s(next(1))%x(s(1)%idx))
    if (abs(r - 3) > 1.0d-12) error stop 7

    call equivalenced()
    ! GFortran reads elements that are already overwritten
    if (any(same_result([1.0d0, 2.0d0, 3.0d0, 4.0d0], [4, 3, 2, 1]) /= 5)) error stop 8
contains
    subroutine equivalenced()
        real(8) :: a(6), b(4), v(6), w(5,2)
        integer :: i(4)
        equivalence (a(2), b(1))
        equivalence (v(1), w(1,1))
        i = [4, 3, 2, 1]
        a = [1, 2, 3, 4, 5, 6]
        a(1:4) = b(i) + a(1:4)
        if (any(a /= [6, 6, 6, 6, 5, 6])) error stop 9
        a = [1, 2, 3, 4, 5, 6]
        a(1:4) = b(4:1:-1)
        if (any(a /= [5, 4, 3, 2, 5, 6])) error stop 10
        w = reshape([1, 2, 3, 4, 5, 6, 7, 8, 9, 10], [5, 2])
        v(2:4) = sum(w(1:3,1:2), dim=2)
        if (any(v /= [1, 7, 9, 11, 5, 6])) error stop 11
    end subroutine
end program
