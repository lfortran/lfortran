! array-spec of implicitly typed names in POINTER and TARGET statements
program pointer_stmt_shape_02
    character(len=30) :: text
    pointer rows(:, :), knots(:)
    target level(2:4), knobs(3)
    namelist /input/ level, width
    target width(2)

    allocate(rows(2, 3))
    rows = 0.5
    if (size(rows, 2) /= 3 .or. abs(sum(rows) - 3.0) > 1e-6) error stop 1
    deallocate(rows)

    text = "&input level=5,6,7 width=2*8 /"
    read(text, nml=input)
    if (lbound(level, 1) /= 2 .or. level(2) /= 5 .or. level(4) /= 7) error stop 2
    if (abs(width(1) - 8.0) > 1e-6 .or. abs(width(2) - 8.0) > 1e-6) error stop 3

    knobs = [1, 2, 3]
    knots => knobs(2:)
    if (size(knots) /= 2 .or. knots(2) /= 3) error stop 5
    call attach(level)
contains
    subroutine attach(list)
        target list(3)
        integer, pointer :: view(:)
        view => list(2:)
        if (size(view) /= 2 .or. view(2) /= 7) error stop 4
    end subroutine
end program
