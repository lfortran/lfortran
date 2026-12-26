! Absent optional arrays as actual arguments of elemental subroutines.
module elemental_optional_array_02_m
    implicit none
    type :: particle_t
        integer :: p = 0
        integer :: p2 = -1
        logical :: on_shell = .false.
    contains
        procedure :: set => particle_set
    end type
contains
    elemental subroutine particle_set(this, p, p2, on_shell)
        class(particle_t), intent(inout) :: this
        integer, intent(in) :: p
        integer, intent(in), optional :: p2
        logical, intent(in), optional :: on_shell
        this%p = p
        if (present(p2)) this%p2 = p2
        if (present(on_shell)) this%on_shell = on_shell
    end subroutine

    subroutine set_all(prt, p, p2, on_shell)
        type(particle_t), intent(inout) :: prt(:)
        integer, intent(in) :: p(:)
        integer, intent(in), optional :: p2(:)
        logical, intent(in), optional :: on_shell
        call prt%set(p, p2, on_shell)
    end subroutine

    ! The optional dummy arguments come first
    elemental subroutine add(a, b, x)
        integer, intent(in), optional :: a, b
        integer, intent(inout) :: x
        x = x + 1
        if (present(a)) x = x + 10*a
        if (present(b)) x = x + 100*b
    end subroutine

    subroutine add_all(x, a, b)
        integer, intent(inout) :: x(:, :)
        integer, intent(in), optional :: a(:, :), b(:, :)
        call add(a, b, x)
    end subroutine
end module

program elemental_optional_array_02
    use elemental_optional_array_02_m
    implicit none
    type(particle_t) :: prt(3)
    integer :: x(2, 3), y(2, 3)
    integer, pointer :: q(:)
    integer :: z(5)

    call set_all(prt, [1, 2, 3])
    if (any(prt%p /= [1, 2, 3])) error stop 1
    if (any(prt%p2 /= -1)) error stop 2
    if (any(prt%on_shell)) error stop 3
    call set_all(prt, [4, 5, 6], [7, 8, 9])
    if (any(prt%p /= [4, 5, 6])) error stop 4
    if (any(prt%p2 /= [7, 8, 9])) error stop 5
    call set_all(prt, [1, 2, 3], on_shell=.true.)
    if (any(prt%p2 /= [7, 8, 9])) error stop 6
    if (.not. all(prt%on_shell)) error stop 7

    x = 0
    y = 2
    call add_all(x)
    if (any(x /= 1)) error stop 8
    call add_all(x, b=y)
    if (any(x /= 202)) error stop 9
    call add_all(x, y)
    if (any(x /= 223)) error stop 10
    call add_all(x, y, y)
    if (any(x /= 444)) error stop 11

    ! A disassociated pointer is an absent argument
    nullify(q)
    z = 0
    call add(q, x=z)
    if (any(z /= 1)) error stop 12
    allocate(q(5))
    q = [1, 2, 3, 4, 5]
    call add(q, x=z)
    if (any(z /= [12, 22, 32, 42, 52])) error stop 13
    deallocate(q)
    print *, "ok"
end program
