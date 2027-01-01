! Substrings of a rank 1 section of a named constant of rank 2 or 3. The value
! is that of the selected row or column, not of the first elements.
module string_section_constant_01_mod
    implicit none
    character(len=5), parameter :: table(3, 2) = reshape( &
        ["red-1", "sky-2", "oak-3", "tin-4", "jam-5", "fig-6"], [3, 2])
    character(len=5), parameter :: shifted(-1:1, 0:1) = table
    character(len=3), parameter :: names(2) = table(3, :)(1:3)
end module

program string_section_constant_01
    use string_section_constant_01_mod
    implicit none
    character(len=3), parameter :: column(3) = table(:, 2)(1:3)
    character(len=1), parameter :: digits(2) = table(2, 2:1:-1)(5:5)
    character(len=2), parameter :: cube(2, 1, 2) = reshape( &
        ["ab", "cd", "ef", "gh"], [2, 1, 2])
    character(len=1), parameter :: depth(2) = cube(2, 1, :)(2:2)
    character(len=3) :: initial(2) = shifted(0, :)(1:3)
    character(len=3) :: a(3, 2), b(2)
    integer :: i

    if (any(names /= ["oak", "fig"])) error stop 1
    if (any(column /= ["tin", "jam", "fig"])) error stop 2
    if (any(digits /= ["5", "2"])) error stop 3
    if (any(depth /= ["d", "h"])) error stop 4
    if (any(initial /= ["sky", "jam"])) error stop 5

    if (.not. any(table(2, :)(1:3) == "jam")) error stop 6
    if (maxval(table(3, :)(1:3)) /= "oak") error stop 7
    b = merge(table(2, :)(1:3), "...", [.true., .false.])
    if (any(b /= ["sky", "..."])) error stop 8
    b = shifted(1, 1:0:-1)(1:3)
    if (any(b /= ["fig", "oak"])) error stop 9

    ! the subscript is not constant
    forall (i = 1:3) a(i, :) = table(i, :)(1:3)
    do i = 1, 3
        if (a(i, 1) /= table(i, 1)(1:3) .or. a(i, 2) /= table(i, 2)(1:3)) error stop 10
    end do
    a = "..."
    forall (i = 1:2) a(:, i) = table(:, 3 - i)(1:3)
    if (any(a(:, 1) /= column) .or. a(2, 2) /= "sky") error stop 11
    a = "..."
    do concurrent (i = 1:3)
        a(i, :) = table(4 - i, :)(1:3)
    end do
    if (a(1, 1) /= "oak" .or. a(1, 2) /= "fig" .or. a(3, 2) /= "tin") error stop 12
    print *, "ok"
end program
