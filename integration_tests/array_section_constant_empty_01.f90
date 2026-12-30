! Assignment of a section of size zero of a named constant
program array_section_constant_empty_01
    implicit none
    integer, parameter :: odds(3) = [1, 3, 5], none(0) = [integer ::]
    real, parameter :: table(2, 3) = reshape([1., 2., 3., 4., 5., 6.], [2, 3])
    character(len=2), parameter :: codes(3) = ["ab", "cd", "ef"]
    integer :: fixed(0), kept(3) = [7, 8, 9]
    integer, allocatable :: a(:), b(:)
    real, allocatable :: r(:, :), s(:, :)
    character(len=2), allocatable :: c(:)

    fixed = odds(3:2)
    if (size(fixed) /= 0) error stop 1
    kept(2:1) = odds(3:2)
    if (any(kept /= [7, 8, 9])) error stop 2

    allocate(b(4))
    a = odds(3:2)
    b = none(:)
    if (.not. allocated(a)) error stop 3
    if (size(a) /= 0 .or. size(b) /= 0) error stop 4
    r = table(:, 2:1)
    s = table(2:1, :)
    if (any(shape(r) /= [2, 0]) .or. any(shape(s) /= [0, 3])) error stop 5
    c = codes(2:1)
    if (.not. allocated(c)) error stop 6
    if (size(c) /= 0) error stop 7
    a = odds(2:3)
    if (size(a) /= 2 .or. any(a /= [3, 5])) error stop 8
    print *, "ok"
end program
