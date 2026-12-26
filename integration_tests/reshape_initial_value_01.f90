! RESHAPE in the initial value of a variable of the main program, of an array
! that is not evaluated at compile time, or that needs a conversion
program reshape_initial_value_01
    implicit none
    integer :: i = -8, j = -7
    integer :: a(2, 2) = reshape([([(i, i = 1, 2)], j = 1, 2)], [2, 2])
    real, save :: b(2, 2) = reshape([([(10*i + j, i = 1, 2)], j = 1, 2)], [2, 2])
    integer, parameter :: c(2, 2) = reshape([([(i*j, i = 1, 2)], j = 1, 2)], [2, 2])
    integer :: d(2, 2) = reshape([([(i + j, i = 1, 2)], j = 1, 3, 2)], [2, 2], order=[2, 1])
    integer :: e(3, 2) = reshape([([(i, i = 1, 2)], j = 1, 2)], [3, 2], pad=[7])
    character(2) :: s(2, 2) = reshape([([(achar(64 + i)//"x", i = 1, 2)], j = 1, 2)], [2, 2])
    logical :: l(2, 2) = reshape([([(i == j, i = 1, 2)], j = 1, 2)], [2, 2])
    integer :: m(2, 2) = reshape(-[(real(i), i = 1, 4)], [2, 2])
    integer :: k = -6
    integer :: n(2, 2, 2) = reshape([([([(100*i + 10*j + k, i = 1, 2)], j = 1, 2)], k = 1, 2)], &
        [2, 2, 2])
    integer :: o(2, 3) = reshape([([(i*j, i = 1, j)], j = 1, 3)], [2, 3])
    if (i /= -8 .or. j /= -7 .or. k /= -6) error stop 1
    if (any(a(:, 1) /= [1, 2]) .or. any(a(:, 2) /= [1, 2])) error stop 2
    if (any(b(:, 1) /= [11, 21]) .or. any(b(:, 2) /= [12, 22])) error stop 3
    if (any(c(:, 1) /= [1, 2]) .or. any(c(:, 2) /= [2, 4])) error stop 4
    if (any(d(1, :) /= [2, 3]) .or. any(d(2, :) /= [4, 5])) error stop 5
    if (any(e(:, 1) /= [1, 2, 1]) .or. any(e(:, 2) /= [2, 7, 7])) error stop 6
    if (any(s(:, 1) /= ["Ax", "Bx"]) .or. any(s(:, 2) /= ["Ax", "Bx"])) error stop 7
    if (.not. (l(1, 1) .and. l(2, 2)) .or. l(1, 2) .or. l(2, 1)) error stop 8
    if (any(m(:, 1) /= [-1, -2]) .or. any(m(:, 2) /= [-3, -4])) error stop 9
    if (any(n(:, 1, 1) /= [111, 211]) .or. any(n(:, 2, 2) /= [122, 222])) error stop 10
    if (any(o(:, 1) /= [1, 2]) .or. any(o(:, 2) /= [4, 3]) .or. &
        any(o(:, 3) /= [6, 9])) error stop 11
    print *, "ok"
end program
