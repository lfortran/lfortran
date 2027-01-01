module class_array_loop_01_mod
    implicit none

    type, abstract :: base_t
    contains
        procedure(next_i), deferred :: next
        procedure(get_i), deferred :: get_val
    end type

    abstract interface
        subroutine next_i(this, out)
            import base_t
            class(base_t), intent(inout) :: this
            real(8), intent(out) :: out(:)
        end subroutine

        function get_i(this) result(v)
            import base_t
            class(base_t), intent(in) :: this
            real(8) :: v
        end function
    end interface

    type, extends(base_t) :: child_t
        integer :: s = 1
    contains
        procedure :: next => child_next
        procedure :: get_val => child_get_val
    end type

contains

    subroutine child_next(this, out)
        class(child_t), intent(inout) :: this
        real(8), intent(out) :: out(:)
        out = 0.5d0
        this%s = this%s + 1
    end subroutine

    function child_get_val(this) result(v)
        class(child_t), intent(in) :: this
        real(8) :: v
        v = 0.25d0
    end function

    subroutine run_subroutine_loop(rngs)
        class(base_t), dimension(:), allocatable, intent(inout) :: rngs
        real(8), allocatable :: rands(:)
        integer :: jj
        allocate(rands(4))
        do jj = 1, 1000000
            call rngs(1)%next(rands)
        end do
        if (abs(rands(1) - 0.5d0) > 1.0d-12) error stop 1
    end subroutine

    subroutine run_function_loop(rngs)
        class(base_t), dimension(:), allocatable, intent(in) :: rngs
        real(8) :: acc
        integer :: jj
        acc = 0.0d0
        do jj = 1, 1000000
            acc = acc + rngs(1)%get_val()
        end do
        if (abs(acc - 250000.0d0) > 1.0d-6) error stop 2
    end subroutine

    subroutine accept_class_star_arr(x, out_val)
        class(*), intent(in) :: x(:)
        integer, intent(out) :: out_val
        select type (x)
        type is (integer)
            out_val = x(1)
        class default
            error stop 3
        end select
    end subroutine

    subroutine run_class_star_loop()
        integer :: arr(2), i, v
        arr = [7, 9]
        v = 0
        do i = 1, 1000000
            call accept_class_star_arr(arr, v)
        end do
        if (v /= 7) error stop 4
    end subroutine

    subroutine run_select_type_loop(rngs)
        class(base_t), dimension(:), allocatable, intent(in) :: rngs
        integer :: i, total
        total = 0
        do i = 1, 1000000
            select type (r => rngs(1))
            type is (child_t)
                total = total + 1
            class default
                error stop 7
            end select
        end do
        if (total /= 1000000) error stop 8
    end subroutine

end module

program class_array_loop_01
    use class_array_loop_01_mod
    implicit none
    class(base_t), allocatable :: rngs(:)
    allocate(child_t :: rngs(1))
    call run_subroutine_loop(rngs)
    call run_function_loop(rngs)
    call run_class_star_loop()
    call run_select_type_loop(rngs)
    select type (r => rngs(1))
    type is (child_t)
        if (r%s /= 1000001) error stop 5
    class default
        error stop 6
    end select
end program
