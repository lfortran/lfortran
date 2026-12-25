program matmul_small_01
    ! MATMUL of a matrix and a vector, with a result of a few elements, whose
    ! operands are pointers, sections and selections with vector subscripts
    implicit none
    type :: box
        real(8), pointer :: p(:, :) => null()
    end type
    type :: t
        type(box), allocatable :: g(:)
        integer, allocatable :: c(:)
    end type
    type(t) :: a
    real(8) :: x(3, 0:9), r(3, 2), s(3), e(3), m(3, 3), w(0:2)
    real(8), target :: store(6, 8)
    integer :: i, j, d

    allocate(a%g(2), a%c(-1:6))
    a%c = [3, 0, 9, 2, 2, 7, 1, 5]
    do j = 0, 9
        x(:, j) = [1.0d0, -2.0d0, 0.5d0] * (j + 1)
    end do
    do j = 1, 8
        store(:, j) = [(i * 0.25d0 - j, i = 1, 6)]
    end do
    allocate(a%g(1)%p(0:2, 8))
    a%g(1)%p = store(:3, :)
    a%g(2)%p => store(::2, :)

    do i = 1, 2
        associate (cn => a%c(-1:6))
            do d = 1, 2
                r(:, d) = matmul(a%g(i)%p, x(d, cn))
                call expected(a%g(i)%p, x(d, cn), e)
                if (any(abs(r(:, d) - e) > 1d-12)) error stop 1
            end do
        end associate
        s = matmul(a%g(i)%p, x(2, 7:0:-1))
        call expected(a%g(i)%p, x(2, 7:0:-1), e)
        if (any(abs(s - e) > 1d-12)) error stop 2
        s(3:1:-1) = matmul(a%g(i)%p, x(3, a%c))
        call expected(a%g(i)%p, x(3, a%c), e)
        if (any(abs(s(3:1:-1) - e) > 1d-12)) error stop 3
    end do

    ! The target is one of the operands
    m = reshape([1, 2, 3, 4, 5, 6, 7, 8, 10], [3, 3])
    w = [1, 2, 3]
    w = matmul(m, w)
    if (any(abs(w - [30, 36, 45]) > 1d-12)) error stop 4
    m(:, 2) = matmul(m, m(:, 2))
    if (any(abs(m(:, 2) - [66, 81, 102]) > 1d-12)) error stop 5
    m(2, :) = matmul(m, m(2, :))
    if (any(abs(m(2, :) - [2 + 66*81 + 7*8, 4 + 81*81 + 8*8, 6 + 102*81 + 10*8]) > 1d-12)) error stop 6

    ! A vector of size zero
    s = matmul(store(:3, 1:0), x(1, 1:0))
    if (any(s /= 0)) error stop 7
    deallocate(a%g(1)%p)
    print *, "ok"

contains

    subroutine expected(m, v, e)
        real(8), intent(in) :: m(:, :), v(:)
        real(8), intent(out) :: e(:)
        integer :: i, k
        e = 0
        do k = 1, size(v)
            do i = 1, size(e)
                e(i) = e(i) + m(i, k)*v(k)
            end do
        end do
    end subroutine

end program
