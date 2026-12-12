module type_bound_result_bound_01_user_m
    use type_bound_result_bound_01_a_m, only: comm_t, double_comm_t, gather, &
        gather_gen, gather_poly, direct_arr, scaled_arr
    implicit none

contains

    subroutine work(comm, x)
        type(comm_t), intent(in) :: comm
        real, allocatable, intent(out) :: x(:, :)
        real :: y(2, comm%n)
        integer :: d(comm%n)
        integer :: sc(comm%n * 2)

        allocate(x(2, comm%n))
        x = gather(comm, [1.0, 2.0])
        if (any(shape(x) /= [2, comm%n])) error stop 1
        if (any(x /= 1.0)) error stop 2

        y = gather_gen(comm, [1.0, 2.0])
        if (any(shape(y) /= [2, comm%n])) error stop 3
        if (any(y /= 2.0)) error stop 4

        d = direct_arr(comm)
        if (size(d) /= comm%n) error stop 5
        if (any(d /= 7)) error stop 6

        sc = scaled_arr(comm, 2)
        if (size(sc) /= comm%n * 2) error stop 7
        if (any(sc /= 2)) error stop 8
    end subroutine work

    subroutine work_double(dc, p)
        type(double_comm_t), intent(in) :: dc
        real, allocatable, intent(out) :: p(:, :)
        allocate(p(2, dc%size()))
        p = gather_poly(dc, [1.0, 2.0])
        if (size(gather_poly(dc, [1.0, 2.0])) /= 2 * dc%n * 2) error stop 9
        if (any(shape(p) /= [2, dc%n * 2])) error stop 10
        if (any(p /= 3.0)) error stop 11
    end subroutine work_double

end module type_bound_result_bound_01_user_m
