module component_update_01_mod
    implicit none
    type, abstract :: base
    end type
    type :: mesh_t
        integer :: n = 0
    end type
    type, extends(base) :: vec
        type(mesh_t), pointer :: mesh => null()
        real(8), allocatable :: c(:)
    end type
    type :: node
        real(8) :: c(4) = 0
        type(node), pointer :: next => null()
    end type
contains
    subroutine axpy(this, a, x)
        class(vec), intent(inout) :: this
        real(8), intent(in) :: a
        class(base), intent(in) :: x
        select type (x)
        class is (vec)
            associate (n => this%mesh%n)
                this%c(:n) = a*x%c(:n) + this%c(:n)
            end associate
        end select
    end subroutine

    subroutine shifted(this, x)
        class(vec), intent(inout) :: this
        class(vec), intent(in) :: x
        this%c(2:4) = x%c(2:4) + this%c(1:3)
    end subroutine

    subroutine renamed(this, x)
        type(vec), intent(inout), target :: this
        type(vec), intent(in) :: x
        associate (y => this)
            this%c(2:4) = y%c(1:3) + x%c(2:4)
        end associate
    end subroutine

    subroutine through_pointer(this)
        type(node), intent(inout), target :: this
        type(node), pointer :: q
        q => this%next
        this%c(2:4) = q%c(1:3) + this%c(2:4)
    end subroutine

    subroutine shared_targets(x, y)
        type(node), intent(inout), target :: x
        type(node), intent(inout), target :: y
        x%c(2:4) = y%c(1:3) + x%c(2:4)
    end subroutine
end module

program component_update_01
    use component_update_01_mod
    implicit none
    type(mesh_t), target :: mesh
    type(vec) :: u, v, w(2)
    type(node), target :: p

    mesh%n = 3
    u%mesh => mesh
    allocate(u%c(4), v%c(4))
    u%c = [1, 2, 3, 4]
    v%c = [10, 20, 30, 40]
    call axpy(u, 2.0d0, v)
    if (any(u%c /= [21, 42, 63, 4])) error stop 1

    u%c = [1, 2, 3, 4]
    call shifted(u, v)
    if (any(u%c /= [1, 21, 32, 43])) error stop 2

    u%c = [1, 2, 3, 4]
    call renamed(u, v)
    if (any(u%c /= [1, 21, 32, 43])) error stop 3

    p%c = [1, 2, 3, 4]
    p%next => p
    call through_pointer(p)
    if (any(p%c /= [1, 3, 5, 7])) error stop 4

    p%c = [1, 2, 3, 4]
    call shared_targets(p, p)
    if (any(p%c /= [1, 3, 5, 7])) error stop 5

    allocate(w(1)%c(4), w(2)%c(4))
    w(1)%c = [1, 2, 3, 4]
    w(2)%c = [10, 20, 30, 40]
    w(1)%c(2:4) = w(2)%c(2:4) + w(1)%c(1:3)
    if (any(w(1)%c /= [1, 21, 32, 43])) error stop 6
end program
