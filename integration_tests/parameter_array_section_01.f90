module parameter_array_section_01_m
    implicit none
    integer, parameter :: mp(3) = [10, 20, 30]
    integer :: xm(2) = mp(2:3)
end module

program parameter_array_section_01
    use parameter_array_section_01_m, only: xm
    implicit none
    integer, parameter :: p(3) = [10, 20, 30]
    integer, parameter :: pl(0:2) = [7, 8, 9]
    integer, parameter :: p2(3, 3) = reshape([1, 2, 3, 4, 5, 6, 7, 8, 9], [3, 3])
    character(len=2), parameter :: cp(3) = ['ab', 'cd', 'ef']
    real, parameter :: rp(3) = [1.5, 2.5, 3.5]
    logical, parameter :: lp(3) = [.true., .false., .true.]
    integer :: x(2) = p(2:3)
    integer, save :: xs(2) = p(2:3)
    integer :: y(3, 2) = p2(:, 1:2)
    integer :: ys(2, 2) = p2(1:3:2, 2:3)
    integer :: row(3) = p2(2, :)
    integer :: z(0) = p(1:0)
    integer :: w(3) = pl(2:0:-1)
    character(len=2) :: c(2) = cp(2:3)
    real :: r(2) = rp(1:2)
    logical :: l(2) = lp(2:3)

    if (any(x /= [20, 30])) error stop 1
    if (any(xs /= [20, 30])) error stop 2
    if (any(y /= reshape([1, 2, 3, 4, 5, 6], [3, 2]))) error stop 3
    if (any(ys /= reshape([4, 6, 7, 9], [2, 2]))) error stop 4
    if (any(row /= [2, 5, 8])) error stop 5
    if (size(z) /= 0) error stop 6
    if (any(w /= [9, 8, 7])) error stop 7
    if (c(1) /= 'cd' .or. c(2) /= 'ef') error stop 8
    if (any(r /= [1.5, 2.5])) error stop 9
    if (l(1) .or. .not. l(2)) error stop 10
    if (any(xm /= [20, 30])) error stop 11
    call sub(1)
    call sub(2)
    print *, x, xs, w
contains
    subroutine sub(n)
        integer, intent(in) :: n
        integer, parameter :: q(4) = [10, 20, 30, 40]
        integer :: s(2) = q(1:4:2)
        if (n == 1 .and. any(s /= [10, 30])) error stop 12
        if (n == 2 .and. any(s /= [11, 31])) error stop 13
        s = s + 1
    end subroutine
end program
