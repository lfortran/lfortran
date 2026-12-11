program type_bound_result_bound_01
    use type_bound_result_bound_01_a_m, only: comm_t, double_comm_t, direct_arr
    use type_bound_result_bound_01_user_m, only: work, work_double
    implicit none
    type(comm_t) :: c1, c2
    type(double_comm_t) :: dc
    real, allocatable :: x(:, :), p(:, :)
    integer, allocatable :: d(:)

    call work(c1, x)
    if (any(shape(x) /= [2, 3])) error stop 12
    if (any(x /= 1.0)) error stop 13
    deallocate(x)

    c2 = comm_t(5)
    call work(c2, x)
    if (any(shape(x) /= [2, 5])) error stop 14
    if (any(x /= 1.0)) error stop 15

    dc = double_comm_t(4)
    call work_double(dc, p)
    if (any(shape(p) /= [2, 8])) error stop 16
    if (any(p /= 3.0)) error stop 17

    allocate(d(c2%n))
    d = direct_arr(c2)
    if (size(d) /= 5 .or. any(d /= 7)) error stop 18

    print *, "ok", shape(x), shape(p)
end program type_bound_result_bound_01
