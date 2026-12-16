! Malformed character type-specs in ALLOCATE statements (#19475).
program allocate_char_type_spec_01
    implicit none
    character(len=:), allocatable :: s

    allocate(character() :: s)
    allocate(character(1)(2) :: s)
    allocate(character(1, 1, 1) :: s)
    allocate(character(kind=1, 5) :: s)
    allocate(character(len=5, 1) :: s)
    allocate(character(1:2) :: s)
    allocate(character(5, len=3) :: s)
    allocate(character(len=1, len=2) :: s)
    allocate(character(kind=1, kind=4) :: s)
    allocate(character(foo=1) :: s)
    allocate(character(kind=2) :: s)
end program allocate_char_type_spec_01
