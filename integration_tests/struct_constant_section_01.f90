module struct_constant_section_01_mod
    implicit none
    type :: shape_t
        integer :: id = 7
        integer :: sizes(3) = [10, 20, 30]
        character(len=4) :: names(2, 2) = reshape( &
            ["cube", "ball", "cone", "ring"], [2, 2])
        real :: weights(0:2) = [0.5, 1.5, 2.5]
        logical :: flags(3) = [.true., .false., .true.]
    end type
    type :: scene_t
        type(shape_t) :: first
    end type
    type(shape_t), parameter :: default_shape = shape_t()
    type(shape_t), parameter :: other_shape = shape_t(sizes=[1, 2, 3])
    type(scene_t), parameter :: scene = scene_t(shape_t(id=8))
contains
    integer function total(x)
        integer, intent(in) :: x(:)
        total = sum(x)
    end function
    subroutine check_names(x)
        character(len=*), intent(in) :: x(:)
        if (size(x) /= 2 .or. len(x) /= 4) error stop 20
        if (x(1) /= "ball" .or. x(2) /= "ring") error stop 21
    end subroutine
end module

program struct_constant_section_01
    use struct_constant_section_01_mod
    implicit none
    character(len=4) :: names(2, 2), row(2)
    integer :: sizes(3), i
    real :: weights(2)
    logical :: flags(2)

    names = default_shape%names(:, :)
    if (any(names /= default_shape%names)) error stop 1
    if (names(1, 1) /= "cube" .or. names(2, 1) /= "ball") error stop 2
    if (names(1, 2) /= "cone" .or. names(2, 2) /= "ring") error stop 3
    row = default_shape%names(2:1:-1, 2)
    if (row(1) /= "ring" .or. row(2) /= "cone") error stop 4
    call check_names(default_shape%names(2, :))

    sizes = default_shape%sizes(3:1:-1)
    if (any(sizes /= [30, 20, 10])) error stop 5
    sizes = other_shape%sizes(:)
    if (any(sizes /= [1, 2, 3])) error stop 6
    if (total(other_shape%sizes(2:3)) /= 5) error stop 7
    i = 2
    if (total(default_shape%sizes(:i)) /= 30) error stop 8
    weights = default_shape%weights(1:)
    if (any(abs(weights - [1.5, 2.5]) > 1e-6)) error stop 9
    flags = default_shape%flags(2:3)
    if (flags(1) .or. .not. flags(2)) error stop 10

    names(:, 1) = scene%first%names(2, :)
    if (names(1, 1) /= "ball" .or. names(2, 1) /= "ring") error stop 11
    sizes(1:2) = scene%first%sizes(1:3:2)
    if (any(sizes(1:2) /= [10, 30])) error stop 12
    print *, "ok"
end program
