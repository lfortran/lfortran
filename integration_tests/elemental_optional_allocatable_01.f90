! An allocatable array, or an expression with one, passed to an optional
! scalar dummy argument of an elemental procedure.
module elemental_optional_allocatable_01_m
    implicit none
contains
    elemental subroutine move(x, step, dt, force)
        real, intent(inout) :: x
        real, intent(in) :: step
        real, intent(in), optional :: dt
        integer, intent(in), optional :: force
        x = x + step
        if (present(dt)) x = x + 10*dt
        if (present(force)) x = x + 100*force
    end subroutine
    elemental integer function total(i, n)
        integer, intent(in) :: i
        integer, intent(in), optional :: n
        total = i
        if (present(n)) total = total + 10*n
    end function
    elemental integer function letters(a, b)
        character(*), intent(in) :: a
        character(*), intent(in), optional :: b
        letters = len_trim(a)
        if (present(b)) letters = letters + 10*len_trim(b)
    end function
    elemental real function twice(x)
        real, intent(in) :: x
        twice = 2*x
    end function
end module

program elemental_optional_allocatable_01
    use elemental_optional_allocatable_01_m
    implicit none
    real, allocatable :: dt(:), grid(:,:)
    real, pointer :: p(:)
    real, target :: t(3) = [3.0, 2.0, 1.0]
    integer, allocatable :: force(:)
    character(4), allocatable :: names(:)
    real :: x(3), y(2,2)

    x = 0
    allocate(dt(3))
    dt = [1.0, 2.0, 3.0]
    call move(x, 1.0, dt)
    if (any(x /= [11.0, 21.0, 31.0])) error stop 1

    x = 0
    allocate(force(0:2))
    force = [3, 2, 1]
    call move(x, dt, force=force)
    if (any(x /= [301.0, 202.0, 103.0])) error stop 2
    if (any(total([1, 2, 3], force) /= [31, 22, 13])) error stop 3

    x = 0
    p => t
    call move(x, 0.0, 2*dt, force + 1)
    if (any(x /= [420.0, 340.0, 260.0])) error stop 4
    call move(x(3:1:-1), 0.0, twice(p))
    if (any(x /= [440.0, 380.0, 320.0])) error stop 5

    y = 0
    allocate(grid(2,2))
    grid = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    call move(y, 0.0, grid)
    if (any(y /= 10*grid)) error stop 6

    allocate(names(2))
    names = ["wxyz", "v   "]
    if (any(letters(["ab ", "c  "], names) /= [42, 11])) error stop 7

    print *, "ok"
end program
