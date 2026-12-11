module type_bound_result_bound_01_a_m
    implicit none

    type :: comm_t
        integer :: n = 3
    contains
        procedure :: size => comm_size
        procedure :: scaled => comm_scaled
        generic :: get_size => size
    end type comm_t

    type, extends(comm_t) :: double_comm_t
    contains
        procedure :: size => double_comm_size
    end type double_comm_t

contains

    pure integer function comm_size(this)
        class(comm_t), intent(in) :: this
        comm_size = this%n
    end function comm_size

    pure integer function double_comm_size(this)
        class(double_comm_t), intent(in) :: this
        double_comm_size = this%n * 2
    end function double_comm_size

    pure integer function comm_scaled(this, factor)
        class(comm_t), intent(in) :: this
        integer, intent(in) :: factor
        comm_scaled = this%n * factor
    end function comm_scaled

    function gather(comm, v) result(r)
        type(comm_t), intent(in) :: comm
        real, intent(in) :: v(:)
        real :: r(size(v), comm%size())
        r = 1.0
    end function gather

    function gather_gen(comm, v) result(r)
        type(comm_t), intent(in) :: comm
        real, intent(in) :: v(:)
        real :: r(size(v), comm%get_size())
        r = 2.0
    end function gather_gen

    function gather_poly(comm, v) result(r)
        class(comm_t), intent(in) :: comm
        real, intent(in) :: v(:)
        real :: r(size(v), comm%size())
        r = 3.0
    end function gather_poly

    function direct_arr(comm) result(r)
        type(comm_t), intent(in) :: comm
        integer :: r(comm%size())
        r = 7
    end function direct_arr

    function scaled_arr(comm, k) result(r)
        type(comm_t), intent(in) :: comm
        integer, intent(in) :: k
        integer :: r(comm%scaled(k))
        r = k
    end function scaled_arr

end module type_bound_result_bound_01_a_m
