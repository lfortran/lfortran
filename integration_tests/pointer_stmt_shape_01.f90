module pointer_stmt_shape_01_mod
    implicit none
    real :: field
    pointer :: field(:, :)
    integer :: store
    target :: store(2:5)
contains
    subroutine attach(view, base)
        ! the statements come before the type declarations
        pointer :: view(:)
        target :: base(4)
        integer :: view, base
        view => base(2:3)
    end subroutine

    integer function count_all(cells, n)
        integer, intent(in) :: n
        real, intent(inout) :: cells
        target :: cells(n, *)
        real, pointer :: row(:)
        row => cells(1, 1:3)
        row = row + 1.0
        count_all = size(cells, 1) * size(row)
    end function

    function evens(n) result(r)
        integer, intent(in) :: n
        integer :: r, i
        pointer :: r(:)
        allocate(r(n))
        r = [(2 * i, i = 1, n)]
    end function
end module

program pointer_stmt_shape_01
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc
    use pointer_stmt_shape_01_mod
    implicit none
    type :: point
        integer :: x = 7
    end type
    real :: memory, grid, scale
    target :: memory(6)
    pointer :: grid(:, :), scale
    character(len=3) :: words, names
    target :: words(2)
    pointer :: names(:)
    type(point) :: corner, corners
    target :: corners(3)
    pointer :: corner(:)
    integer :: block(4), i
    target :: block
    integer :: window
    pointer :: window(:)
    integer, pointer :: list(:)
    complex :: wave
    target :: wave(-1:1)
    pointer :: tail(:)
    complex :: tail

    memory = [(real(i), i = 1, 6)]
    call c_f_pointer(c_loc(memory), grid, [2, 3])
    if (any(shape(grid) /= [2, 3])) error stop 1
    if (abs(grid(2, 3) - 6.0) > 1e-6) error stop 2
    grid(1, 2) = 30.0
    if (abs(memory(3) - 30.0) > 1e-6) error stop 3
    scale => memory(4)
    if (abs(scale - 4.0) > 1e-6) error stop 4

    words = ["one", "two"]
    names => words(2:1:-1)
    if (names(1) /= "two" .or. names(2) /= "one") error stop 5

    corner => corners(2:)
    corners(3)%x = 8
    if (size(corner) /= 2 .or. corner(1)%x /= 7 .or. corner(2)%x /= 8) error stop 6

    block = [1, 2, 3, 4]
    call attach(window, block)
    if (size(window) /= 2 .or. window(2) /= 3) error stop 7

    allocate(field(2, 2))
    field = 1.5
    if (abs(sum(field) - 6.0) > 1e-6) error stop 8
    deallocate(field)
    if (associated(field)) error stop 9

    if (lbound(store, 1) /= 2 .or. ubound(store, 1) /= 5) error stop 10
    store = 3
    window => store(4:)
    window = 1
    if (sum(store) /= 8) error stop 11

    memory = 0.0
    if (count_all(memory, 2) /= 6) error stop 12
    if (abs(sum(memory) - 3.0) > 1e-6 .or. abs(memory(5) - 1.0) > 1e-6) error stop 13

    list => evens(3)
    if (sum(list) /= 12) error stop 14
    deallocate(list)

    wave = (1.0, 2.0)
    tail => wave(0:)
    if (size(tail) /= 2 .or. abs(aimag(tail(2)) - 2.0) > 1e-6) error stop 15
end program
