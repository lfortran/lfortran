! An array of a module whose lower bound is an expression with a named constant
! of another module. The program does not have access to the constant.
module module_array_bounds_01_const
    implicit none
    integer, parameter :: halo = 2
    integer, parameter :: shift(2) = [4, 7]
end module

module module_array_bounds_01_data
    use module_array_bounds_01_const
    implicit none
    real :: field(-halo:halo, 0:halo) = 1.5
    integer :: flags(halo:2*halo) = [3, 1, 2]
    character(len=halo) :: names(1-halo:halo) = ["ab", "cd", "ef", "gh"]
    logical :: mask(shift(1):shift(2)) = .true.
    type :: cell
        integer :: id(-halo:halo) = 6
    end type
    type(cell) :: cells(-halo:-1)
end module

module module_array_bounds_01_work
    use module_array_bounds_01_data, only: field, flags, names, mask, cells
    implicit none
contains
    real function total(x)
        real, intent(in) :: x(:, :)
        total = 0
        if (any(lbound(x) /= 1) .or. any(shape(x) /= [5, 3])) error stop 1
        total = sum(x)
    end function

    integer function longest(c)
        character(*), intent(in) :: c(:)
        if (size(c) /= 4) error stop 2
        if (c(1) // c(4) /= "abgh") error stop 3
        longest = len(c)
    end function

    subroutine check()
        real, allocatable :: copy(:, :), scaled(:, :)
        field(-2, 0) = 2.5
        if (abs(total(field) - 23.5) > 1e-5) error stop 4
        if (abs(total(field + 1) - 38.5) > 1e-5) error stop 5
        if (longest(names) /= 2) error stop 6
        allocate(copy, source=field)
        if (any(lbound(copy) /= [-2, 0])) error stop 7
        if (any(ubound(copy) /= [2, 2])) error stop 8
        allocate(scaled(5, 3))
        scaled = 2 * field
        if (any(lbound(scaled) /= 1)) error stop 9
        if (abs(sum(scaled) - 47) > 1e-5) error stop 10
        if (count(mask) /= 4 .or. lbound(mask, 1) /= 4) error stop 11
        associate (f => flags)
            if (lbound(f, 1) /= 2 .or. ubound(f, 1) /= 4) error stop 12
            if (f(3) /= 1) error stop 13
        end associate
        if (lbound(cells, 1) /= -2 .or. size(cells) /= 2) error stop 14
        if (sum(cells(-1)%id) /= 30) error stop 15
        if (lbound(cells(-2)%id, 1) /= -2) error stop 16
    end subroutine
end module

program module_array_bounds_01
    use module_array_bounds_01_work, only: check
    implicit none
    call check()
    print *, "ok"
end program
