program where_mask_02
    ! The mask is evaluated before the assignments, whether or not it reads
    ! what they define
    implicit none
    real(8) :: a(6), b(6), m(2,3)
    integer :: idx(6)
    a = [1, -2, 3, -4, 5, -6]
    b = 0
    where (a > 0)
        a = -a
    elsewhere
        b = a
    end where
    if (any(a /= [-1, -2, -3, -4, -5, -6])) error stop 1
    if (any(b /= [0, -2, 0, -4, 0, -6])) error stop 2

    idx = [2, 3, 4, 5, 6, 1]
    a = [1, -2, 3, -4, 5, -6]
    where (a(idx) > 0) a = 10
    if (any(a /= [1, 10, 3, 10, 5, 10])) error stop 3

    m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    where (m(:,3:1:-1) > 3)
        m = 0
    elsewhere
        m = m + 1
    end where
    if (any(m /= reshape([0, 0, 4, 0, 6, 7], [2, 3]))) error stop 4
end program
