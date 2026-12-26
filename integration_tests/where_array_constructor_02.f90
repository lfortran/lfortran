module where_array_constructor_02_mod
    implicit none
    integer :: n_calls = 0
contains

    integer function counted(k)
        integer, intent(in) :: k
        n_calls = n_calls + 1
        counted = 3*k
    end function

    pure integer function plus_one(k)
        integer, intent(in) :: k
        plus_one = k + 1
    end function

end module

program where_array_constructor_02
    ! An array constructor in a WHERE construct is evaluated once and without
    ! masked control, when its statement is reached (F2023 10.2.3.2)
    use where_array_constructor_02_mod
    implicit none
    integer :: u(5), v(5), w(3, 5), i, j, k, n
    integer, allocatable :: e(:)
    logical :: q(5)

    v = [3, 1, 4, 1, 5]
    n = size(v)

    ! Reductions that depend on the implied DO variable
    u = [1, 2, 3, 4, 5]
    where (u > 2) u = [(sum(v(1:i)), i=1, 5)]
    if (any(u /= [1, 2, 8, 9, 14])) error stop 1
    u = [1, 2, 3, 4, 5]
    where (u /= 3) u = u - [(size([(k, k=1, i)]), i=1, 5)]
    if (any(u /= [0, 0, 3, 0, 0])) error stop 2
    q = .false.
    where (v > 1) q = [(any(v(i:n) == 1), i=1, n)]
    if (any(q .neqv. [.true., .false., .true., .false., .false.])) error stop 3

    ! The constructors read the target and what the statements before assign,
    ! also in the masks of ELSEWHERE and of a nested construct
    u = [1, 2, 3, 4, 5]
    where (u > 4)
        u = 0
    elsewhere (u > [(maxval(v(1:i)) - 1, i=1, 5)])
        u = -[(sum(u(i:5)), i=1, 5)]
    elsewhere
        u = 10*u
        u = u + [(minval(u(1:i)), i=1, 5)]
    end where
    if (any(u /= [20, 30, 40, -4, 0])) error stop 4
    u = [1, 2, 3, 4, 5]
    where (u > 1)
        u = 6 - u
        where (u <= [(count(u(1:i) > 1), i=1, 5)])
            u = u*[(sum(u(1:i)), i=1, 5)]
        elsewhere
            u = [(sum(v(i:5)), i=1, 5)]
        end where
    end where
    if (any(u /= [1, 11, 10, 20, 11])) error stop 5

    ! Items that are arrays
    allocate(e(5))
    e = 7
    where (v > 1) e = [2*v(1:n/2), v(3:n)]
    if (any(e /= [6, 7, 4, 7, 5])) error stop 6
    where (e > 4) e = [e(4:5), e(1:3)] + [(v(i:i+1), i=1, 3, 2), 1]
    if (any(e /= [10, 6, 4, 8, 5])) error stop 7

    ! Function references are evaluated once, also without true elements
    u = 1
    where (v == 1) u = [(counted(i), i=1, 5)]
    if (any(u /= [1, 6, 1, 12, 1])) error stop 8
    if (n_calls /= 5) error stop 9
    where (v > 5) u = [counted(1), counted(2), 0, 0, 0]
    if (any(u /= [1, 6, 1, 12, 1])) error stop 10
    if (n_calls /= 7) error stop 11
    where (v > 2) u = [plus_one(counted(2)), 2, 3, 4, 5]
    if (any(u /= [7, 6, 3, 12, 5])) error stop 12
    if (n_calls /= 8) error stop 13

    ! A row of a matrix, in DO and in FORALL
    w = 1
    w(2, :) = v
    do j = 1, 3
        where (w(j, :) > 1) w(j, :) = [(sum(w(1:j, i)), i=1, 5)]
    end do
    if (any(w(2, :) /= [4, 1, 5, 1, 6])) error stop 14
    forall (j = 1:3)
        where (w(j, :) == 1) w(j, :) = [(sum(v(1:k)), k=1, 5)]
    end forall
    if (any(w(1, :) /= [3, 4, 8, 9, 14])) error stop 15
    if (any(w(2, :) /= [4, 4, 5, 9, 6])) error stop 16

    print *, "ok"
end program
