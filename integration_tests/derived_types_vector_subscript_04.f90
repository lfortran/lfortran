module derived_types_vector_subscript_04_mod
    implicit none
    type :: box_t
        integer :: neighbors(4)
        integer :: parent
    end type
    type :: mg_t
        type(box_t), allocatable :: boxes(:)
    end type
contains
    subroutine set_nb(mg, ids, nb, val)
        type(mg_t), intent(inout) :: mg
        integer, intent(in) :: ids(:), nb, val
        mg%boxes(ids)%neighbors(nb) = val
    end subroutine

    subroutine set_parent(boxes, ids, val)
        type(box_t), intent(inout) :: boxes(:)
        integer, intent(in) :: ids(:), val
        boxes(ids)%parent = val
    end subroutine

    function get_nb(mg, ids, nb) result(r)
        type(mg_t), intent(in) :: mg
        integer, intent(in) :: ids(:), nb
        integer :: r(size(ids))
        r = mg%boxes(ids)%neighbors(nb)
    end function
end module

program derived_types_vector_subscript_04
    use derived_types_vector_subscript_04_mod
    implicit none
    type :: t
        integer :: c(2)
        integer :: p
    end type
    type :: s_t
        type(t) :: w(3)
    end type
    type(t) :: a(3), g(3, 2)
    type(s_t) :: s
    type(mg_t) :: mg
    integer :: ids(2), r(2), q(2, 2), v(2), i, j

    ! a local array, element of an array component after a vector subscript
    a(1)%c = 1
    a(2)%c = 2
    a(3)%c = 3
    ids = [1, 3]
    r = a(ids)%c(2)
    if (any(r /= [1, 3])) error stop 1
    if (sum(a(ids)%c(2)) /= 4) error stop 2
    a(ids)%c(2) = 5
    if (any(a%c(2) /= [5, 2, 5])) error stop 3
    if (any(a%c(1) /= [1, 2, 3])) error stop 4
    a(ids)%c(1) = [7, 8]
    if (any(a%c(1) /= [7, 2, 8])) error stop 5
    a([3, 2])%c(2) = a([1, 1])%c(1) + 1
    if (any(a%c(2) /= [5, 8, 8])) error stop 6

    ! a scalar component after a vector subscript
    a%p = [1, 2, 3]
    a(ids)%p = 0
    if (any(a%p /= [0, 2, 0])) error stop 11
    v = [4, 6]
    a(ids)%p = a([2, 2])%p * 2 + v
    if (any(a%p /= [8, 2, 10])) error stop 12
    a(ids)%c(1) = a(2:3)%p
    if (any(a%c(1) /= [2, 2, 10])) error stop 13

    ! an array component of a scalar, and rank two
    s%w = a
    s%w(ids)%c(2) = -1
    if (any(s%w%c(2) /= [-1, 8, -1])) error stop 14
    r = s%w([2, 1])%c(1)
    if (any(r /= [2, 2])) error stop 15
    do j = 1, 2
        do i = 1, 3
            g(i, j)%c = [i, j]
        end do
    end do
    q = g([3, 1], [2, 1])%c(1)
    if (any(q /= reshape([3, 1, 3, 1], [2, 2]))) error stop 16
    g([3, 1], 1:2)%c(2) = 0
    if (any(g(:, 1)%c(2) /= [0, 1, 0])) error stop 17
    if (any(g(:, 2)%c(2) /= [0, 2, 0])) error stop 18

    ! an allocatable array component of a derived type, through dummies
    allocate(mg%boxes(5))
    do i = 1, 5
        mg%boxes(i)%neighbors = 0
    end do
    call set_nb(mg, [2, 4], 3, 7)
    do i = 1, 5
        if (mg%boxes(i)%neighbors(3) /= merge(7, 0, mod(i, 2) == 0)) error stop 7
        if (mg%boxes(i)%neighbors(1) /= 0) error stop 8
    end do
    do i = 1, 5
        mg%boxes(i)%neighbors = 10*i + [1, 2, 3, 4]
    end do
    r = get_nb(mg, [5, 2], 4)
    if (any(r /= [54, 24])) error stop 9
    mg%boxes([1, 3])%neighbors(2) = 0
    if (any(mg%boxes%neighbors(2) /= [0, 22, 0, 42, 52])) error stop 10
    mg%boxes%parent = 0
    call set_parent(mg%boxes, [2, 4], 7)
    if (any(mg%boxes%parent /= [0, 7, 0, 7, 0])) error stop 19
    print *, "ok"
end program
