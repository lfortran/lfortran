! reshape of character arrays whose size or length is only known at run time,
! assigned to allocatable variables that the assignment allocates
module character_reshape_04_m
    implicit none
contains
    subroutine unique_names(names, list)
        character(len=*), intent(in) :: names(:, :)
        character(len=:), intent(out), allocatable :: list(:)
        list = reshape(names, [size(names)])
    end subroutine

    subroutine unique_names_3(names, list)
        character(len=*), intent(in) :: names(:, :)
        character(len=3), intent(out), allocatable :: list(:)
        list = reshape(names, [size(names)])
    end subroutine
end module

program character_reshape_04
    use character_reshape_04_m
    implicit none
    character(len=2) :: names(2, 3)
    character(len=:), allocatable :: list(:), grid(:, :)
    character(len=3), allocatable :: list_3(:)

    names = reshape(["aa", "bb", "cc", "dd", "ee", "ff"], [2, 3])
    call unique_names(names, list)
    if (len(list) /= 2 .or. size(list) /= 6) error stop
    if (any(list /= ["aa", "bb", "cc", "dd", "ee", "ff"])) error stop
    call unique_names_3(names, list_3)
    if (size(list_3) /= 6) error stop
    if (any(list_3 /= ["aa", "bb", "cc", "dd", "ee", "ff"])) error stop
    call unique_names(names(:, 3:1:-1), list)
    if (any(list /= ["ee", "ff", "cc", "dd", "aa", "bb"])) error stop
    ! The variable takes another shape
    list_3 = reshape(names(:, 1:2), [4])
    if (size(list_3) /= 4) error stop
    if (any(list_3 /= ["aa", "bb", "cc", "dd"])) error stop
    list_3 = reshape(list_3, [2], order=[1])
    if (size(list_3) /= 2) error stop
    if (any(list_3 /= ["aa", "bb"])) error stop
    grid = reshape(list, [3, 2])
    if (any(shape(grid) /= [3, 2]) .or. len(grid) /= 2) error stop
    if (any(grid(:, 1) /= ["ee", "ff", "cc"])) error stop
    if (any(grid(:, 2) /= ["dd", "aa", "bb"])) error stop
end program
