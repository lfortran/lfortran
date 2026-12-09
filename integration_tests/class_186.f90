module class_186_mod
    implicit none

    type, abstract :: abs_t
    contains
        procedure(ni), deferred, nopass, private :: ni
    end type

    abstract interface
        subroutine ni()
        end subroutine
    end interface

    type, extends(abs_t) :: concrete_t
        integer :: val = 0
    contains
        procedure, nopass, private :: ni => concrete_ni
    end type

contains

    subroutine concrete_ni()
    end subroutine

    subroutine check_optional_scalar(u, expect_present)
        class(abs_t), optional, intent(in) :: u
        logical, intent(in) :: expect_present
        if (.false.) print *, shape(u)
        if (present(u) .neqv. expect_present) error stop
        if (present(u)) then
            if (size(shape(u)) /= 0) error stop
        end if
    end subroutine

    subroutine check_nonoptional_scalar(x)
        class(abs_t), intent(in) :: x
        if (.false.) print *, shape(x)
        if (size(shape(x)) /= 0) error stop
    end subroutine

    subroutine check_array_inquiries(arr, n)
        class(abs_t), intent(in) :: arr(:)
        integer, intent(in) :: n
        integer :: sh(1), lb(1), ub(1)
        if (.false.) print *, shape(arr)
        sh = shape(arr)
        lb = lbound(arr)
        ub = ubound(arr)
        if (sh(1) /= n) error stop
        if (lb(1) /= 1) error stop
        if (ub(1) /= n) error stop
    end subroutine

end module

program class_186
    use class_186_mod
    implicit none

    type(concrete_t) :: obj
    type(concrete_t) :: arr(3)

    call check_optional_scalar(expect_present=.false.)
    call check_optional_scalar(obj, expect_present=.true.)
    call check_nonoptional_scalar(obj)
    call check_array_inquiries(arr, 3)
end program
