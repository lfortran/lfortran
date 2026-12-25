! The caller is an external procedure whose name sorts before those of the
! procedures that it calls, so its interface bodies are seen before the
! definitions, which give the dummy procedures explicit interfaces.
subroutine ask_all()
    implicit none
    interface
        subroutine fill_row(cell, row)
            implicit none
            real(8), external :: cell
            real(8), intent(out) :: row(:)
        end subroutine
        integer function longest(namer, last)
            implicit none
            character(8), external :: namer
            integer, intent(in) :: last
        end function
        subroutine walk(visit, path)
            implicit none
            external :: visit
            integer, intent(inout) :: path(:)
        end subroutine
        real(8) function slope(curve, at)
            implicit none
            procedure(real(8)) :: curve
            real(8), intent(in) :: at
        end function
        subroutine zigzag(turn, position)
            implicit none
            external :: turn
            integer, intent(inout) :: position
        end subroutine
    end interface
    real(8), external :: half_square, parabola
    character(8), external :: spell
    external :: visit_node, turn_left, before_slope
    real(8) :: row(3)
    real(8) :: rate
    integer :: path(3), position

    call fill_row(half_square, row)
    if (any(abs(row - [0.5d0, 2.0d0, 4.5d0]) > 1d-12)) error stop 1

    if (longest(spell, 4) /= 5) error stop 2

    path = [3, 1, 2]
    call walk(visit_node, path)
    if (any(path /= [31, 12, 23])) error stop 3

    ! These two are defined in the other file.
    if (abs(slope(parabola, 3.0d0) - 6.0d0) > 1d-6) error stop 4
    position = 2
    call zigzag(turn_left, position)
    if (position /= -4) error stop 5
    call before_slope(rate)
    if (abs(rate - 2.0d0) > 1d-12) error stop 6
end subroutine

subroutine fill_row(cell, row)
    implicit none
    interface
        real(8) function cell(column)
            implicit none
            integer, intent(in) :: column
        end function
    end interface
    real(8), intent(out) :: row(:)
    integer :: column
    do column = 1, size(row)
        row(column) = cell(column)
    end do
end subroutine

integer function longest(namer, last)
    implicit none
    interface
        character(8) function namer(number)
            implicit none
            integer, intent(in) :: number
        end function
    end interface
    integer, intent(in) :: last
    integer :: number
    character(8) :: text
    longest = 0
    do number = 1, last
        text = namer(number)
        longest = max(longest, len_trim(text))
    end do
end function

subroutine walk(visit, path)
    implicit none
    interface
        subroutine visit(node, step)
            implicit none
            integer, intent(inout) :: node
            integer, intent(in) :: step
        end subroutine
    end interface
    integer, intent(inout) :: path(:)
    integer :: step
    do step = 1, size(path)
        call visit(path(step), step)
    end do
end subroutine

real(8) function half_square(column)
    implicit none
    integer, intent(in) :: column
    half_square = column**2 / 2.0d0
end function

character(8) function spell(number)
    implicit none
    integer, intent(in) :: number
    character(8), parameter :: words(4) = [character(8) :: "one", "two", "three", "four"]
    spell = words(number)
end function

subroutine visit_node(node, step)
    implicit none
    integer, intent(inout) :: node
    integer, intent(in) :: step
    node = 10 * node + step
end subroutine

program external_48
    implicit none
    call ask_all()
end program
