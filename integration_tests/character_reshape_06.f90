module character_reshape_06_mod
implicit none
contains

! Depends on the length, the shape and every element of `a`
pure integer function code(a)
    character(*), intent(in) :: a(:,:)
    integer :: i, j
    code = len(a)
    do j = 1, size(a, 2)
        do i = 1, size(a, 1)
            code = mod(code*7 + ichar(a(i,j)(1:1)) - 96 + 30*size(a, 1), 9973)
        end do
    end do
end function

function copy(a) result(r)
    character(*), intent(in) :: a(:,:)
    character(len(a)) :: r(size(a, 1), size(a, 2))
    r = a
end function

subroutine fixed_length(c)
    character(2), intent(in) :: c(4)
    integer :: a(code(reshape(c, [2, 2])))
    character(code(reshape(c, [1, 3]))) :: b
    integer :: d(merge(3, 4, is_contiguous(reshape(c, [2, 2]))))
    if (size(a) /= 9322) error stop 1
    if (len(b) /= 2462) error stop 2
    if (size(d) /= 3) error stop 3
end subroutine

subroutine explicit_shape(c, k)
    integer, intent(in) :: k
    character(*), intent(in) :: c(4)
    integer :: a(code(reshape(c, [2, 2])))
    integer :: b(code(reshape(c, [2, 2], order=[2, 1])))
    integer :: d(code(reshape(c, [k, 2])))
    integer :: e(code(reshape(c, [k, 2], order=[2, 1])))
    integer :: f(code(reshape(c, [2, 3], pad=["yy", "zz"])))
    integer :: g(code(reshape(c, [k, 3], pad=["yy", "zz"], order=[2, 1])))
    if (size(a) /= 9322) error stop 11
    if (size(b) /= 9364) error stop 12
    if (size(d) /= 9322) error stop 13
    if (size(e) /= 9364) error stop 14
    if (size(f) /= 8674) error stop 15
    if (size(g) /= 4035) error stop 16
end subroutine

subroutine assumed_shape(c, k, expected)
    integer, intent(in) :: k, expected(4)
    character(2), intent(in) :: c(:)
    integer :: a(code(reshape(c, [2, 2])))
    integer :: b(code(reshape(c, [k, 2], order=[2, 1])))
    integer :: d(code(reshape(c, [k, 3], pad=["yy", "zz"])))
    integer :: e(code(reshape(c, [2, 3], pad=["yy", "zz"], order=[2, 1])))
    if (size(a) /= expected(1)) error stop 21
    if (size(b) /= expected(2)) error stop 22
    if (size(d) /= expected(3)) error stop 23
    if (size(e) /= expected(4)) error stop 24
end subroutine

subroutine statements(c)
    character(*), intent(in) :: c(4)
    if (len(spread(reshape(c, [2, 2], order=[2, 1]), 1, 2)) /= 2) error stop 31
    associate (k => spread(reshape(c, [2, 2], order=[2, 1]), 1, 2))
        if (any(shape(k) /= [2, 2, 2])) error stop 32
        if (any(k(1,:,1) /= ["aa", "cc"])) error stop 33
        if (any(k(2,:,2) /= ["bb", "dd"])) error stop 34
    end associate
    associate (k => copy(reshape(c, [2, 2], order=[2, 1])))
        if (any(k(:,1) /= ["aa", "cc"])) error stop 35
        if (any(k(:,2) /= ["bb", "dd"])) error stop 36
    end associate
end subroutine

end module

program character_reshape_06
use character_reshape_06_mod
implicit none
character(2) :: c(4) = ["aa", "bb", "cc", "dd"]
call fixed_length(c)
call explicit_shape(c, 2)
call assumed_shape(c, 2, [9322, 9364, 8674, 4035])
call assumed_shape(c(4:1:-1), 2, [417, 375, 1168, 7697])
call statements(c)
end program
