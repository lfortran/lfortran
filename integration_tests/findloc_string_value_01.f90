! FINDLOC with a string VALUE that is not a plain variable
program findloc_string_value_01
    implicit none
    character(6), parameter :: names(4) = ['red   ', 'green ', 'blue  ', 'green ']
    character(6) :: colors(4)
    character(8) :: q
    character(:), allocatable :: s
    character(:), pointer :: p
    integer :: i(1)

    colors = names
    q = 'green'
    allocate(character(5) :: s, p)
    s = 'green'
    p = 'green'

    if (findloc(names, trim(q), 1) /= 2) error stop 1
    if (findloc(colors, trim(q), 1) /= 2) error stop 2
    i = findloc(colors, trim(q))
    if (i(1) /= 2) error stop 3
    if (findloc(colors, trim(q), dim=1, back=.true.) /= 4) error stop 4
    if (findloc(colors, trim(q), dim=1, mask=[.true., .false., .true., .true.]) /= 4) &
        error stop 5
    if (findloc(colors, adjustl('  blue'), 1) /= 3) error stop 6
    if (findloc(colors, s, 1) /= 2) error stop 7
    if (findloc(colors, p, 1) /= 2) error stop 8
    if (findloc(colors, q, 1) /= 2) error stop 9
    if (findloc(colors, 'blue', 1) /= 3) error stop 10
    if (findloc(colors, lookup(3), 1) /= 3) error stop 11
    if (findloc(colors, trim(q) // 'x', 1) /= 0) error stop 12
    deallocate(p)

contains

    function lookup(k) result(r)
        integer, intent(in) :: k
        character(:), allocatable :: r
        r = trim(names(k))
    end function

end program
