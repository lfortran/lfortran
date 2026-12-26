module vector_subscript_09_mod
    implicit none
    integer, parameter :: faces(8) = [1, 3, 2, 4, 2, 1, 4, 3]
    type :: cell
        real(8), allocatable :: x(:,:)
        integer, allocatable :: nodes(:)
        integer, pointer :: map(:,:) => null()
    end type
contains
    subroutine select_nodes(c, x, first, last)
        real(8), intent(out) :: c(:,:)
        real(8), intent(in) :: x(:,:)
        integer, intent(in) :: first, last
        c(:,:last-first+1) = x(:,faces(first:last))
    end subroutine

    subroutine copy_cell(this, other, i)
        class(cell), intent(in) :: this
        class(cell), intent(inout) :: other
        integer, intent(in) :: i
        other%x(:,:4) = this%x(:,this%map(:,i))
        other%nodes(:4) = this%nodes(this%map(:,i))
    end subroutine

    subroutine midpoints(this, i)
        class(cell), intent(inout) :: this
        integer, intent(in) :: i
        this%x(:,4+i) = sum(this%x(:,faces(2*i-1:2*i)), dim=2)/2
    end subroutine
end module

program vector_subscript_09
    use vector_subscript_09_mod
    implicit none
    type(cell) :: a, b
    integer, target :: map(4,2)
    integer :: idx(6), k
    integer, allocatable :: f(:)
    real(8) :: c(3,4), v(6), w(6)

    allocate(a%x(3,6), a%nodes(6), b%x(3,6), b%nodes(6))
    a%x = reshape([(real(k, 8), k = 1, 18)], [3, 6])
    a%nodes = [10, 20, 30, 40, 50, 60]
    map = reshape([4, 3, 2, 1, 6, 1, 5, 2], [4, 2])
    a%map => map

    c = 0
    call select_nodes(c, a%x, 2, 4)
    if (any(c(1,:) /= [7, 4, 10, 0])) error stop 1

    b%x = 0
    b%nodes = 0
    call copy_cell(a, b, 2)
    if (any(b%x(3,:) /= [18, 3, 15, 6, 0, 0])) error stop 2
    if (any(b%nodes /= [60, 10, 50, 20, 0, 0])) error stop 3

    call midpoints(a, 1)
    call midpoints(a, 2)
    if (any(a%x(:,5) /= [4, 5, 6])) error stop 4
    if (any(a%x(:,6) /= [7, 8, 9])) error stop 5

    ! The assignment defines elements of the subscript
    idx = [2, 3, 4, 5, 6, 1]
    idx(2:5) = idx(idx(1:4))
    if (any(idx /= [2, 3, 4, 5, 6, 1])) error stop 6
    idx = [2, 1, 4, 3, 6, 5]
    idx(1:3) = 10*idx(idx(2:4))
    if (any(idx /= [20, 30, 40, 3, 6, 5])) error stop 7

    ! The subscript of the target is a section
    idx = [6, 5, 4, 3, 2, 1]
    v = [1, 2, 3, 4, 5, 6]
    w = 0
    w(idx(2:4)) = v(2:4) + v(idx(1:3))
    if (any(w /= [0, 0, 8, 8, 8, 0])) error stop 8
    v(idx(1:3)) = v(idx(2:4))
    if (any(v /= [1, 2, 3, 3, 4, 5])) error stop 9

    allocate(f(4))
    f = a%nodes(faces(5:8))
    if (any(f /= [20, 10, 40, 30])) error stop 10
end program
