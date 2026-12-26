module array_section_copy_in_01_mod
    implicit none
contains
    subroutine scale(x, s)
        real(8), intent(inout) :: x(:)
        real(8), intent(in) :: s
        integer :: i
        do i = 1, size(x)
            x(i) = s*x(i) + sum(x)
        end do
    end subroutine

    subroutine scale2(x, s)
        real(8), intent(inout) :: x(:,:)
        integer, intent(in) :: s
        integer :: i, j
        do j = 1, size(x, 2)
            do i = 1, size(x, 1)
                x(i,j) = s*x(i,j) + i + 10*j
            end do
        end do
    end subroutine

    recursive subroutine nested(x, depth)
        real(8), intent(inout) :: x(:)
        integer, intent(in) :: depth
        if (depth > 0) call nested(x(1:size(x):2), depth - 1)
        x = x + 1
    end subroutine
end module

program array_section_copy_in_01
    use array_section_copy_in_01_mod
    implicit none
    real(8) :: a(3,4)
    real(8), allocatable :: big(:,:), line(:)
    integer :: i, k

    a = reshape([(real(i, 8), i = 1, 12)], [3, 4])
    call scale(a(2,:), 2.0d0)
    if (any(a(2,:) /= [30, 64, 129, 256])) error stop 1
    if (any(a(1,:) /= [1, 4, 7, 10])) error stop 2
    if (any(a(3,:) /= [3, 6, 9, 12])) error stop 3

    ! Copies that are made in a loop, too large for the stack
    allocate(big(2, 3000))
    big = 1
    do k = 1, 50
        call scale2(big(1:1,:), 1)
        call scale2(big(:,1:3000:7), 0)
    end do
    if (big(1,1) /= 11) error stop 4
    if (big(2,8) /= 22) error stop 5
    if (big(1,2) /= 1 + 50*21) error stop 6
    if (big(2,2) /= 1) error stop 7

    allocate(line(16))
    line = 0
    call nested(line(16:1:-1), 3)
    if (any(line /= [1, 2, 1, 3, 1, 2, 1, 4, 1, 2, 1, 3, 1, 2, 1, 4])) error stop 8
end program
