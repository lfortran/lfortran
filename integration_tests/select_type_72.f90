program select_type_72
    ! An allocatable scalar component assigned to a class(*) selector inside
    ! TYPE IS must copy its value, not its data pointer (#18716).
    implicit none

    type :: t_i1
        integer(1), allocatable :: v
    end type
    type :: t_r
        real, allocatable :: v
    end type

    type(t_i1) :: x
    type(t_r) :: z
    integer(1) :: y
    real :: w

    allocate(x%v)
    x%v = 7_1
    call get_i1(x, y)
    if (y /= 7_1) error stop

    allocate(z%v)
    z%v = 3.5
    call get_r(z, w)
    if (abs(w - 3.5) > 1.e-6) error stop

    print *, 'ok'

contains

    subroutine get_i1(this, out)
        class(t_i1), intent(in) :: this
        class(*), intent(out) :: out
        select type (out)
        type is (integer(1))
            out = this%v
        end select
    end subroutine

    subroutine get_r(this, out)
        class(t_r), intent(in) :: this
        class(*), intent(out) :: out
        select type (out)
        type is (real)
            out = this%v
        end select
    end subroutine

end program select_type_72
