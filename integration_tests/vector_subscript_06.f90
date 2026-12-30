module vector_subscript_06_mod
    implicit none
    type :: props_t
        real(8), allocatable :: vol(:), vof(:)
        integer, allocatable :: fcell(:,:)
    end type
contains
    subroutine weights(this, r)
        type(props_t), intent(in) :: this
        real(8), intent(out) :: r(:,:)
        real(8) :: w(2)
        integer :: j
        do j = 1, size(this%fcell, 2)
            associate (cn => this%fcell(:,j))
                w = this%vol(cn)*this%vof(cn)
                r(:,j) = w + this%vol(cn(2:1:-1))
            end associate
        end do
    end subroutine
end module

program vector_subscript_06
    use vector_subscript_06_mod
    implicit none
    type(props_t) :: p
    real(8) :: r(2,2), a(-1:2)
    integer :: k(3), n(3), m(2,3), i
    real(8), allocatable :: b(:)
    allocate(p%vol(3), p%vof(3), p%fcell(2,2))
    p%vol = [1, 2, 3]
    p%vof = [4, 5, 6]
    p%fcell = reshape([3, 1, 1, 2], [2, 2])
    call weights(p, r)
    if (any(r /= reshape([19, 7, 6, 11], [2, 2]))) error stop 1
    a = [1, 2, 3, 4]
    k = [2, -1, 0]
    ! The value reads the target, as an element or as a subscript
    a(0:2) = a(k)*2 + a(0:2)
    if (any(a /= [1, 10, 5, 8])) error stop 2
    k = [3, 1, 2]
    k = k(k) + 1
    if (any(k /= [3, 4, 2])) error stop 3
    k = [3, 1, 2]
    n = [10, 20, 30]
    k = n(k) + k
    if (any(k /= [33, 11, 22])) error stop 4
    ! A scalar subscript that is an element of the target
    k = [2, 1, 1]
    n = [3, 2, 1]
    m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    k = m(k(1), n)*k
    if (any(k /= [12, 4, 2])) error stop 5
    i = 1
    n = m(i + 1, [1, 3, 2]) - n
    if (any(n /= [-1, 4, 3])) error stop 6
    ! Reallocation to the shape of the value
    allocate(b(1))
    k = [2, -1, 0]
    b = a(k) + 1
    if (size(b) /= 3) error stop 7
    if (any(b /= [9, 2, 11])) error stop 8
    b = a(k(1:2)) + b(2:3)
    if (size(b) /= 2) error stop 9
    if (any(b /= [10, 12])) error stop 10
end program
