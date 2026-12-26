! As realloc_lhs_character_01, for assignments that GFortran 16 compiles to
! wrong lengths or values: an elemental function, a component and rank 2.
module realloc_lhs_character_02_mod
    implicit none
    type :: names_t
        character(:), allocatable :: list(:)
    end type
contains
    subroutine check(x, expected)
        character(*), intent(in) :: x(:), expected(:)
        if (len(x) /= len(expected)) error stop "length"
        if (size(x) /= size(expected)) error stop "shape"
        if (any(x /= expected)) error stop "value"
    end subroutine

    elemental function doubled(x) result(r)
        character(*), intent(in) :: x
        character(2*len(x)) :: r
        r = x // x
    end function
end module

program realloc_lhs_character_02
    use realloc_lhs_character_02_mod
    implicit none
    character(:), allocatable :: v(:), m(:, :)
    type(names_t) :: x

    v = ["one", "two"]
    v = doubled(v)
    call check(v, ["oneone", "twotwo"])

    x%list = ["one", "two"]
    x%list = x%list // "!"
    call check(x%list, ["one!", "two!"])

    allocate(character(1) :: m(2, 2))
    m(:, 1) = ["a", "b"]
    m(:, 2) = ["c", "d"]
    m = m // m(2, 1)
    call check(m(:, 1), ["ab", "bb"])
    call check(m(:, 2), ["cb", "db"])
end program
