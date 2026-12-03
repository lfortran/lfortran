module class_optional_08_mod
    ! An omitted optional class(t) array of a type with allocatable and
    ! pointer components, omitted in a branch that does not run (#14231)
    implicit none
    type :: mat_t
        integer :: i = 0
        real, allocatable :: d(:)
        type(mat_t), pointer :: next => null()
    end type
    type, extends(mat_t) :: big_mat_t
        integer, allocatable :: e(:, :)
    end type
contains
    subroutine work(v)
        class(mat_t), optional, intent(inout) :: v(:, :)
        if (present(v)) v(1, 1)%i = size(v)
    end subroutine

    subroutine work_out(v)
        class(mat_t), optional, intent(out) :: v(:)
        if (present(v)) v%i = 5
    end subroutine

    subroutine forward(v)
        class(mat_t), optional, intent(inout) :: v(:, :)
        call work(v)
    end subroutine

    subroutine caller(omit)
        logical, intent(in) :: omit
        type(mat_t) :: a(2, 2)
        type(mat_t) :: b(3)
        class(mat_t), allocatable :: c(:, :)
        allocate(big_mat_t :: c(2, 3))
        allocate(a(1, 1)%d(4))
        if (omit) then
            call work()
            call work_out()
            call forward()
        else
            call work(a)
            if (a(1, 1)%i /= 4) error stop
            call forward(c)
            if (c(1, 1)%i /= 6) error stop
            call work_out(b)
            if (any(b%i /= 5)) error stop
        end if
    end subroutine
end module

program class_optional_08
    use class_optional_08_mod
    implicit none
    integer :: k
    do k = 1, 3
        call caller(.false.)
        call caller(.true.)
    end do
    print *, "ok"
end program
