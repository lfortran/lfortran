! A final subroutine that has the name of a generic interface
module final_generic_name_01_user
    use final_generic_name_01_m, only: t, e, holder
    implicit none
contains
    subroutine scalar()
        type(t) :: v
        v%i = 5
    end subroutine

    subroutine component()
        type(holder) :: v
        v%c%i = 6
    end subroutine

    subroutine array()
        type(t) :: v(3)
        v%i = [1, 2, 3]
    end subroutine

    subroutine extended()
        type(e) :: v
        v%i = 8
        allocate(v%a(2))
    end subroutine

    subroutine reset(x)
        type(t), intent(out) :: x
        x%i = 1
    end subroutine
end module

program final_generic_name_01
    use final_generic_name_01_m
    use final_generic_name_01_user
    implicit none
    type(t), allocatable :: v
    class(t), allocatable :: p
    integer :: k
    call local()
    if (finals /= 4) error stop
    call scalar()
    if (finals /= 9) error stop
    call component()
    if (finals /= 15) error stop
    call array()
    if (finals /= 15 .or. array_finals /= 6) error stop
    call extended()
    if (finals /= 23 .or. sub_finals /= 2) error stop
    allocate(v)
    v%i = 10
    deallocate(v)
    if (finals /= 33) error stop
    allocate(e :: p)
    p%i = 20
    select type (p)
    type is (e)
        allocate(p%a(5))
    end select
    deallocate(p)
    if (finals /= 53 .or. sub_finals /= 7) error stop
    allocate(v)
    v%i = 30
    call reset(v)
    if (finals /= 83 .or. v%i /= 1) error stop
    v = t(2)
    if (finals /= 84) error stop
    call in_submodule()
    if (finals /= 93) error stop
    k = 1
    call destroy(k)
    if (k /= 0) error stop
end program
