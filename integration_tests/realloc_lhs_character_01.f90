! An allocatable character array is assigned a value that reads the array
! itself. The value has another length or shape, so the array is reallocated:
! the value must be evaluated before that.
module realloc_lhs_character_01_mod
    implicit none
contains
    subroutine check(x, expected)
        character(*), intent(in) :: x(:), expected(:)
        if (len(x) /= len(expected)) error stop "length"
        if (size(x) /= size(expected)) error stop "shape"
        if (any(x /= expected)) error stop "value"
    end subroutine

    subroutine add_suffix(x, suffix)
        character(:), allocatable, intent(inout) :: x(:)
        character(*), intent(in) :: suffix
        x = x // suffix
    end subroutine

    subroutine reset(x)
        character(:), allocatable, intent(inout) :: x(:)
        x = ["one", "two"]
    end subroutine
end module

program realloc_lhs_character_01
    use realloc_lhs_character_01_mod
    implicit none
    character(:), allocatable :: v(:), w(:)
    character(4), allocatable :: f(:)
    integer :: i

    call reset(v)
    v = v // "--"
    call check(v, ["one--", "two--"])

    call reset(v)
    v = "<" // v // ">"
    call check(v, ["<one>", "<two>"])

    call reset(v)
    v = v // v
    call check(v, ["oneone", "twotwo"])

    ! An element of the array is an operand too
    call reset(v)
    v = v // v(2)(2:3)
    call check(v, ["onewo", "twowo"])

    call reset(v)
    v = v(1)(2:3) // v
    call check(v, ["neone", "netwo"])

    call reset(v)
    v = v // ["1", "2"]
    call check(v, ["one1", "two2"])

    ! The value is shorter, or has another shape
    call reset(v)
    v = v(:)(2:2) // v(1)(1:1)
    call check(v, ["no", "wo"])

    call reset(v)
    v = v(1:1) // v(2)
    call check(v, ["onetwo"])

    call reset(v)
    w = ["a", "b", "c"]
    v = w // v(2)
    call check(v, ["atwo", "btwo", "ctwo"])

    call reset(v)
    do i = 1, 3
        v = v // "x"
    end do
    call check(v, ["onexxx", "twoxxx"])

    call reset(v)
    call add_suffix(v, "ab")
    call check(v, ["oneab", "twoab"])

    ! The length is fixed, the shape changes
    f = ["abcd", "efgh"]
    f = ["xy"] // f(2)(3:4)
    call check(f, ["xygh"])
end program
