! Operations on substrings of a section with constant bounds, s(1:2)(1:1),
! of a named constant and of a variable
program string_section_constant_02
    implicit none
    character(len=5), parameter :: birds(4) = ["heron", "egret", "raven", "finch"]
    character(len=1), parameter :: initials(3) = [birds(1:2)(1:1), "?"]
    character(len=1), parameter :: joined(4) = [birds(3:4)(1:1), birds(1:2)(1:1)]
    character(len=3), parameter :: marked(2) = birds(2:3)(1:2) // "*"
    character(len=5) :: grid(2, 2) = reshape(birds, [2, 2])
    character(len=3) :: x(2)
    character(len=2) :: m(4, 1)
    logical :: l(4), found(2)
    integer :: i

    if (any(initials /= ["h", "e", "?"])) error stop 1
    if (any(joined /= ["r", "f", "h", "e"])) error stop 2
    if (any(marked /= ["eg*", "ra*"])) error stop 3

    l = birds(:)(1:1) == "r"
    if (any(l .neqv. [.false., .false., .true., .false.])) error stop 4
    if (count(birds(4:1:-1)(2:2) < "h") /= 3) error stop 5
    if (any(birds(3:2)(1:1) == "r")) error stop 6
    x = birds(1:2)(1:2) // "-"
    if (any(x /= ["he-", "eg-"])) error stop 7
    x = birds(1:3:2)(1:1) // birds(2:4:2)(4:5)
    if (any(x /= ["het", "rch"])) error stop 8
    m = reshape(birds(:)(4:5), [4, 1])
    if (m(1, 1) /= "on" .or. m(4, 1) /= "ch") error stop 9

    if (any(lbound(birds(2:4)(1:2)) /= 1)) error stop 10
    if (any(ubound(birds(2:4)(1:2)) /= 3)) error stop 11
    if (any(lbound(grid(2, 1:2)(1:2)) /= 1)) error stop 12
    if (any(ubound(grid(2, 1:2)(1:2)) /= 2)) error stop 13

    ! a section in the mask of a FORALL
    found = .false.
    forall (i = 1:2, any(grid(i, 1:2)(1:1) == "r")) found(i) = .true.
    if (.not. found(1) .or. found(2)) error stop 14
    print *, "ok"
end program
