module contiguous_result_01_mod
    implicit none
contains
    pure function smooth(x, w) result(r)
        real(8), intent(in) :: x(:), w(:)
        real(8) :: r(size(x))
        integer :: i
        r = x*w(1)
        do i = 2, size(x)
            r(i) = r(i) + w(2)*x(i-1)
        end do
    end function

    pure function norm(x) result(r)
        real(8), intent(in) :: x(:,:)
        real(8) :: r
        r = sum(x**2)
    end function

    pure function corner(x) result(r)
        integer, intent(in) :: x(:,:)
        integer :: r(2)
        r = [x(1,1), x(size(x,1),size(x,2))]
    end function
end module

program contiguous_result_01
    use contiguous_result_01_mod
    implicit none
    real(8) :: a(3,4), w(2)
    integer :: b(3,4), i

    a = reshape([(real(i, 8), i = 1, 12)], [3, 4])
    b = reshape([(i, i = 1, 12)], [3, 4])
    w = [1, 10]
    if (any(smooth(a(:,2), w) /= [4, 45, 56])) error stop 1
    if (any(smooth(a(2,:), w) /= [2, 25, 58, 91])) error stop 2
    if (any(smooth(a(3,4:1:-1), w) /= [12, 129, 96, 63])) error stop 3
    a(2,:) = smooth(a(2,:), w)
    if (any(a(2,:) /= [2, 25, 58, 91])) error stop 4
    if (norm(a(:,1:2)) /= 1 + 4 + 9 + 16 + 625 + 36) error stop 5
    if (norm(a(1:3:2,:)) /= 1 + 9 + 16 + 36 + 49 + 81 + 100 + 144) error stop 6
    if (any(corner(b) /= [1, 12])) error stop 7
    if (any(corner(b(3:1:-2,2:3)) /= [6, 7])) error stop 8
end program
