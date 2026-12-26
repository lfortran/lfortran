! Elementwise assignments to selections with vector subscripts, and SUM over
! the last dimension of a selection accumulated into the target
module vector_subscript_07_m
    implicit none
    type :: t
        real(8), allocatable :: x(:,:), y(:,:,:), b(:)
        integer, allocatable :: idx(:), start(:)
    end type
contains
    subroutine eliminate(this, b1, b2, a12)
        type(t), intent(in) :: this
        real(8), intent(in) :: b1(:), a12(:)
        real(8), intent(inout) :: b2(:)
        real(8) :: s
        integer :: j
        do j = 1, size(b1)
            s = b1(j)
            associate (list => this%idx(this%start(j):this%start(j+1)-1), &
                    a => a12(this%start(j):this%start(j+1)-1))
                b2(list) = b2(list) - a*s
            end associate
        end do
    end subroutine

    subroutine centers(this, c, j, scale)
        class(t), intent(in) :: this
        real(8), intent(out) :: c(0:3)
        integer, intent(in) :: j
        real(8), intent(in) :: scale(:)
        c(0) = -1
        associate (list => this%idx(this%start(j):this%start(j+1)-1))
            c(1:) = scale + sum(this%x(:,list), dim=2)/size(list)
        end associate
    end subroutine

    subroutine reads_target(x, idx)
        real(8), intent(inout) :: x(:,:)
        integer, intent(in) :: idx(:)
        x(:,1) = sum(x(:,idx), dim=2)
        x(:,2) = x(:,2) + sum(x(:,1:3), dim=2)
    end subroutine
end module

program vector_subscript_07
    use vector_subscript_07_m
    implicit none
    type(t) :: s
    real(8) :: b2(6), c(0:3), v(3), m(3,2), w(3,4), old(3,4), none(3)
    integer :: i, j, k, p(3)
    real(8), target :: tg(5)
    real(8), pointer :: q(:)

    s%idx = [4, 2, 6, 1, 3]
    s%start = [1, 3, 6]
    b2 = 0
    call eliminate(s, [2.0_8, 3.0_8], b2, [1.0_8, 2.0_8, 3.0_8, 4.0_8, 5.0_8])
    if (any(b2 /= [-12, -4, -15, -2, 0, -9])) error stop 1

    allocate(s%x(3,6), s%y(3,2,5))
    do j = 1, 6
        do i = 1, 3
            s%x(i,j) = 10*j + i
        end do
    end do
    call centers(s, c, 1, [0.0_8, 1.0_8, 2.0_8])
    if (any(c /= [-1, 31, 33, 35])) error stop 2
    call centers(s, c, 2, [100.0_8, 0.0_8, 0.0_8])
    if (any(abs(c - [-1.0_8, 100+100/3.0_8+1, 100/3.0_8+2, 100/3.0_8+3]) > 1e-12_8)) &
        error stop 3

    ! Rank 2 result
    do k = 1, 5
        do j = 1, 2
            do i = 1, 3
                s%y(i,j,k) = 100*k + 10*j + i
            end do
        end do
    end do
    m = 2*sum(s%y(:,:,s%idx(4:5)), dim=3)
    do j = 1, 2
        do i = 1, 3
            if (m(i,j) /= 2*(400 + 20*j + 2*i)) error stop 4
        end do
    end do
    m = sum(s%y(:,2:1:-1,5:1:-2), dim=3)
    do j = 1, 2
        do i = 1, 3
            if (m(i,j) /= 900 + 3*(10*(3-j) + i)) error stop 5
        end do
    end do

    ! No elements
    none = 5
    p(1) = 0
    none = 1 + sum(s%x(:,s%idx(1:p(1))), dim=2)
    if (any(none /= 1)) error stop 6
    none = sum(s%x(:,3:2), dim=2)
    if (any(none /= 0)) error stop 7

    ! The value reads the target
    w = reshape([(real(i, 8), i = 1, 12)], [3, 4])
    old = w
    call reads_target(w, [1, 4, 1])
    v = old(:,1)*2 + old(:,4)
    if (any(w(:,1) /= v)) error stop 8
    if (any(w(:,2) /= 2*old(:,2) + v + old(:,3))) error stop 9
    v = [1, 2, 3]
    v = v + sum(old(:,[2,3]), dim=2)
    if (any(v /= [1+4+7, 2+5+8, 3+6+9])) error stop 10

    ! Shifted selections of the same array
    b2 = [1, 2, 3, 4, 5, 6]
    p = [2, 3, 4]
    b2(p) = b2(p-1) + 1
    if (any(b2 /= [1, 2, 3, 4, 5, 6])) error stop 11
    b2(p) = b2(p) + b2(p(3:1:-1))
    if (any(b2 /= [1, 6, 6, 6, 5, 6])) error stop 12

    ! A pointer may name elements of the target
    tg = [1, 2, 3, 4, 5]
    q => tg(1:3)
    tg([2, 3, 4]) = q + tg([2, 3, 4])
    if (any(tg /= [1, 3, 5, 7, 5])) error stop 13
end program
