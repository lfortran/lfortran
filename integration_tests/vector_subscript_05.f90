module vector_subscript_05_mod
    implicit none
    type :: mesh_t
        integer, allocatable :: cface(:)
        real(8), allocatable :: normal(:,:), w(:)
    end type
contains
    subroutine interp(m, xf, first, last, r)
        type(mesh_t), intent(in) :: m
        real(8), intent(in) :: xf(0:,:)
        integer, intent(in) :: first, last
        real(8), intent(out) :: r(5)
        integer :: dim
        dim = 2
        associate (fn => m%cface(first:last))
            r(1) = sum(m%w(fn))
            r(2) = sum(m%w(fn)*abs(m%normal(dim,fn)))
            r(3) = dot_product(m%w(fn), xf(dim-2,fn))
            r(4) = dot_product(m%w(fn)*abs(m%normal(dim,fn)), xf(dim-1,fn))
            r(5) = maxval(m%normal(1,fn))
        end associate
    end subroutine
end module

program vector_subscript_05
    use vector_subscript_05_mod
    implicit none
    type(mesh_t) :: m
    real(8) :: r(5), xf(0:1,4), a(-1:2), x
    integer :: idx(3), k(2), i, mat(2,3)
    integer(8) :: idx8(2)
    complex(8) :: z(3), c
    logical :: l(4)
    allocate(m%cface(5), m%normal(2,4), m%w(4))
    m%cface = [4, 2, 1, 3, 2]
    m%w = [1, 2, 3, 4]
    m%normal = reshape([1, -1, 2, -2, 3, -3, 4, -4], [2, 4])
    xf = reshape([1, 2, 3, 4, 5, 6, 7, 8], [2, 4])
    call interp(m, xf, 2, 4, r)
    if (any(r /= [6d0, 14d0, 22d0, 72d0, 3d0])) error stop 1
    call interp(m, xf, 3, 2, r)
    if (any(r(1:4) /= 0) .or. r(5) /= -huge(r)) error stop 2
    ! Lower bounds other than 1, repeated and reversed subscripts
    a = [1, 2, 3, 4]
    idx = [2, -1, 2]
    if (sum(a(idx)) /= 9) error stop 3
    if (product(a(idx) + 1) /= 50) error stop 4
    if (minval(a(idx(3:1:-1))) /= 1) error stop 5
    idx8 = [0_8, 1_8]
    if (dot_product(a(idx8), a(idx8)) /= 13) error stop 6
    ! The target is a subscript or an element of the operand
    k = [1, 2]
    k(1) = sum(k(k))
    if (k(1) /= 3) error stop 7
    a(0) = sum(a(idx))
    if (a(0) /= 9) error stop 8
    ! Rank two selections, and a scalar subscript that is an array element
    mat = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    k = [3, 1]
    if (sum(mat(:,k)) /= 14) error stop 9
    if (sum(mat(k(2):2,k)) /= 14) error stop 10
    if (sum(mat([2, 1],k)*2) /= 28) error stop 11
    if (sum(mat(k(2),k)) /= 6) error stop 12
    ! Masks and logical reductions
    l = [.true., .false., .true., .false.]
    idx = [1, 3, 1]
    if (.not. all(l(idx))) error stop 13
    if (any(l([2, 4]))) error stop 14
    if (count(l(idx)) /= 3) error stop 15
    if (sum(idx(idx), mask=l(idx)) /= 3) error stop 16
    z = [(1, 1), (2, 0), (0, 3)]
    c = dot_product(z(idx), z(idx))
    if (abs(c - 13) > 1e-12) error stop 17
    ! Inside expressions, conditions and loops
    x = 0
    do i = 1, 3
        if (sum(m%w(idx)) > i) x = x + sum(m%w(idx))/dot_product(m%w(idx), m%w(idx))
    end do
    if (abs(x - 15d0/11) > 1e-12) error stop 18
end program
