! A character array is assigned a value that reads one of its elements. The
! value must be evaluated before the first element is defined.
module string_array_element_overlap_01_mod
    implicit none
contains
    subroutine check(x, expected)
        character(*), intent(in) :: x(:), expected(:)
        if (size(x) /= size(expected)) error stop "shape"
        if (any(x /= expected)) error stop "value"
    end subroutine

    subroutine assign_dummy(x)
        character(*), intent(inout) :: x(:)
        x = x(1)(3:3) // x(:)(1:2)
    end subroutine
end module

program string_array_element_overlap_01
    use string_array_element_overlap_01_mod
    implicit none
    type :: item_t
        integer :: n = 0
        character(2) :: c = ""
    end type
    character(3), parameter :: init(3) = ["abc", "def", "ghi"]
    character(3) :: s(3)
    character(3), allocatable :: f(:)
    character(:), allocatable :: v(:)
    type(item_t) :: x(3)

    s = init
    s = s(1)(3:3) // s(:)(1:2)
    call check(s, ["cab", "cde", "cgh"])

    s = init
    s = s(1)(3:3) // s(3:1:-1)
    call check(s, ["cgh", "cde", "cab"])

    s = init
    s = s(1)(3:3) // ["pq", "rs", "tu"]
    call check(s, ["cpq", "crs", "ctu"])

    s = init
    s(1:2) = s(1)(3:3) // s(2:3)(1:2)
    call check(s, ["cde", "cgh", "ghi"])

    s = init
    call assign_dummy(s)
    call check(s, ["cab", "cde", "cgh"])

    allocate(f(3))
    f = init
    f = f(1)(3:3) // f(:)(1:2)
    call check(f, ["cab", "cde", "cgh"])

    allocate(character(3) :: v(3))
    v = init
    v = v(1)(3:3) // v(:)(1:2)
    call check(v, ["cab", "cde", "cgh"])

    ! A scalar value
    s = init
    s = s(1)(3:3) // "zz"
    call check(s, ["czz", "czz", "czz"])

    s = init
    s = s(1)(2:3) // "w"
    call check(s, ["bcw", "bcw", "bcw"])

    x%c = ["ab", "cd", "ef"]
    x%c = x(1)%c(2:2) // x%c
    call check(x%c, ["ba", "bc", "be"])
end program
