! assumed-rank dummy arguments declared in attribute statements
module pointer_stmt_shape_03_mod
    implicit none
    type :: cell
        integer :: id = 4
    end type
contains
    integer function count_target(box)
        real :: box
        target :: box(..)
        count_target = 100*rank(box) + size(box)
    end function

    integer function count_type_later(box)
        target :: box(..)
        real, intent(in) :: box
        count_type_later = 100*rank(box) + size(box)
    end function

    integer function count_dimension(box)
        real :: box
        dimension :: box(..)
        target :: box
        count_dimension = 100*rank(box) + size(box)
    end function

    integer function count_allocatable(box)
        real, allocatable :: box
        dimension :: box(..)
        count_allocatable = 10*rank(box)
        if (allocated(box)) count_allocatable = count_allocatable + 1
    end function

    integer function count_cells(box)
        type(cell) :: box
        target :: box(..)
        count_cells = 100*rank(box) + size(box)
    end function

    integer function count_text(box)
        character(len=*) :: box
        target :: box(..)
        count_text = 1000*len(box) + 100*rank(box) + size(box)
    end function

    subroutine scale_values(box)
        real :: box
        target :: box(..)
        select rank (box)
        rank (0)
            box = 2*box
        rank (1)
            box(:) = 3*box(:)
        rank (2)
            box(2, :) = 4*box(2, :)
        end select
    end subroutine
end module

program pointer_stmt_shape_03
    use pointer_stmt_shape_03_mod
    implicit none
    real, target :: s, v(5), m(3, 2)
    real, allocatable :: a(:, :), b
    type(cell) :: c, d(2, 2, 3)
    character(len=3) :: t(4)
    s = 1.5; v = 1.0; m = 1.0; t = "abc"

    if (count_target(s) /= 1) error stop 1
    if (count_target(v) /= 105) error stop 2
    if (count_target(m) /= 206) error stop 3
    if (count_target(m(1:2, :)) /= 204) error stop 4
    if (count_type_later(s) /= 1) error stop 5
    if (count_type_later(v) /= 105) error stop 6
    if (count_type_later(m) /= 206) error stop 7
    if (count_dimension(s) /= 1) error stop 8
    if (count_dimension(v) /= 105) error stop 9
    if (count_dimension(m) /= 206) error stop 10

    if (count_allocatable(a) /= 20) error stop 11
    allocate(a(2, 2), b)
    if (count_allocatable(a) /= 21) error stop 12
    if (count_allocatable(b) /= 1) error stop 13
    deallocate(a, b)

    if (count_cells(c) /= 1) error stop 14
    if (count_cells(d) /= 312) error stop 15
    if (count_text(t(1)) /= 3001) error stop 16
    if (count_text(t) /= 3104) error stop 17

    call scale_values(s)
    call scale_values(v)
    call scale_values(m)
    if (abs(s - 3.0) > 1e-6) error stop 18
    if (abs(sum(v) - 15.0) > 1e-6) error stop 19
    if (abs(sum(m) - 12.0) > 1e-6 .or. abs(m(2, 2) - 4.0) > 1e-6) error stop 20
end program
