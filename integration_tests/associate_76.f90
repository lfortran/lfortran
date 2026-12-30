module associate_76_mod
    implicit none
    type :: t
        real(8), allocatable :: b(:,:)
        integer, allocatable :: k(:,:)
    end type
contains
    ! `n` names integers, which share no storage with the real target
    subroutine disjoint_type(s, g, x)
        type(t), intent(in) :: s
        real(8), intent(inout) :: g(:,:)
        real(8), intent(in) :: x(:)
        integer :: j
        do j = 1, size(g, 2)
            associate (n => s%k(:,j))
                if (n(1) > 0) g(:,j) = s%b(:,j)*(x(n(2)) - x(n(1)))
            end associate
        end do
    end subroutine
    ! `p` names a part of another variable
    subroutine other_variable(s, g)
        type(t), intent(in) :: s
        real(8), intent(inout) :: g(:,:)
        integer :: j
        do j = 1, size(g, 2)
            associate (p => s%b(:,j))
                g(:,j) = p(3:1:-1) + g(:,j)
            end associate
        end do
    end subroutine
end module

program associate_76
    ! An assignment whose target or value is an associate name: the value is
    ! evaluated before any element of the target, also if it reads the
    ! selector of the target as a scalar
    use associate_76_mod
    implicit none
    type :: ints
        integer :: v(5), w(5)
    end type
    type(t) :: s
    type(ints) :: r
    real(8) :: g(3,2), x(3)
    integer :: l(5)
    l = [1, 2, 3, 4, 5]
    associate (p => l)
        p(1:4) = p(1:4)*l(2)
    end associate
    if (any(l /= [2, 4, 6, 8, 5])) error stop 1
    r%v = [1, 2, 3, 4, 5]
    r%w = 10*r%v
    associate (p => r%v(2:5), q => r%w)
        p(:) = p(:)*r%v(3)
        if (any(r%v /= [1, 6, 9, 12, 15])) error stop 2
        p(:) = p(:)*q(2)
        if (any(r%v /= [1, 120, 180, 240, 300])) error stop 3
    end associate
    allocate(s%b(3,2), s%k(2,2))
    s%b = reshape([10, 20, 30, 40, 50, 60], [3, 2])
    s%k = reshape([1, 2, 3, 1], [2, 2])
    x = [1, 3, 7]
    call disjoint_type(s, g, x)
    if (any(g(:,1) /= [20, 40, 60])) error stop 4
    if (any(g(:,2) /= [-240, -300, -360])) error stop 5
    g = 1
    call other_variable(s, g)
    if (any(g(:,1) /= [31, 21, 11])) error stop 6
    if (any(g(:,2) /= [61, 51, 41])) error stop 7
end program
