! An array constructor with an implied DO that uses the FORALL index
program forall_array_constructor_01
    implicit none
    type :: t
        integer :: k = 0
        integer, allocatable :: v(:)
    end type
    integer :: a(3) = [10, 20, 30], b(3), m(3, 3), i, j, k, l
    logical :: q(3)
    type(t) :: x(3), y(3, 2)

    x(1)%v = [1]
    x(2)%v = [2, 2]
    x(3)%v = [3, 3, 3]

    ! array items
    forall (k = 1:3) b(k) = sum([(a(i:), i = k, 3)])
    if (any(b /= [140, 80, 30])) error stop
    forall (k = 1:3) b(k) = sum([(x(i)%v, i = 1, k)])
    if (any(b /= [1, 5, 14])) error stop
    forall (k = 1:3) b(k) = size([((a(j:i), j = 1, i), i = 1, k)])
    if (any(b /= [1, 4, 10])) error stop
    forall (k = 1:3) q(k) = any([(a(i:), i = k, 3)] == 10)
    if (any(q .neqv. [.true., .false., .false.])) error stop

    ! with an array expression beside the loop
    forall (k = 1:3) b(k) = sum([(a(i:), i = k, 3), abs(a(k:))])
    if (any(b /= [200, 130, 60])) error stop

    ! scalar items, a mask, two indices
    forall (k = 1:3) m(:, k) = [(k*i, i = 1, 3)]
    if (any(m /= reshape([1, 2, 3, 2, 4, 6, 3, 6, 9], [3, 3]))) error stop
    b = 0
    forall (k = 1:3, sum([(a(i:), i = k, 3)]) > 50) b(k) = k
    if (any(b /= [1, 2, 0])) error stop
    m = 0
    forall (k = 1:3, l = 1:3, k < l) m(k, l) = sum([(a(i:l), i = k, l)])
    if (any(m /= reshape([0, 0, 0, 50, 0, 0, 140, 80, 0], [3, 3]))) error stop

    ! beside a constructor that does not use the index
    l = 3
    forall (k = 1:3) b(k) = sum([(i*i, i = 1, l)]*[(k*i, i = 1, l)])
    if (any(b /= [36, 72, 108])) error stop

    ! the values are those before the assignment
    m = reshape([1, 2, 3, 4, 5, 6, 7, 8, 9], [3, 3])
    forall (k = 1:3) m(:, k) = [(m(k, i:i), i = 1, 3)]
    if (any(m /= reshape([1, 4, 7, 2, 5, 8, 3, 6, 9], [3, 3]))) error stop

    ! structure constructors (#19528)
    forall (k = 1:2) y(:, k) = [(t(10*i + k), i = 1, 3)]
    if (any(y%k /= reshape([11, 21, 31, 12, 22, 32], [3, 2]))) error stop
end program
