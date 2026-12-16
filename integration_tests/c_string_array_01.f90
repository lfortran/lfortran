program c_string_array_01
    implicit none
    character(5) :: arr(3)
    character(4) :: lb(0:2)
    character(4) :: mat(2, 3)
    character(5) :: tmp
    integer :: i, j

    ! 1D fixed-size character array: assignment, padding, truncation, comparison
    arr(1) = "abc"
    arr(2) = "hello"
    arr(3) = "toolong"

    if (arr(1) /= "abc") error stop 1
    if (arr(1) /= "abc  ") error stop 2
    if (len(arr(1)) /= 5) error stop 3
    if (arr(2) /= "hello") error stop 4
    if (arr(3) /= "toolo") error stop 5

    print *, arr(1), arr(2), arr(3)

    ! Element-to-scalar, scalar-to-element, element-to-element
    tmp = arr(2)
    if (tmp /= "hello") error stop 6
    arr(2) = arr(1)
    if (arr(2) /= "abc  ") error stop 7
    arr(3) = tmp
    if (arr(3) /= "hello") error stop 8

    ! Substring assignment on an array element
    arr(1)(2:3) = "XY"
    if (arr(1) /= "aXY  ") error stop 9
    if (arr(1)(2:3) /= "XY") error stop 10

    ! Non-default lower bound
    lb(0) = "zero"
    lb(1) = "one"
    lb(2) = "two"
    if (lb(0) /= "zero") error stop 11
    if (lb(1) /= "one ") error stop 12
    if (lb(2) /= "two ") error stop 13

    ! 2D fixed-size character array
    mat(1, 1) = "r1c1"
    mat(2, 1) = "r2c1"
    mat(1, 2) = "r1c2"
    mat(2, 2) = "r2c2"
    mat(1, 3) = "r1c3"
    mat(2, 3) = "r2c3"
    if (mat(1, 1) /= "r1c1") error stop 14
    if (mat(2, 1) /= "r2c1") error stop 15
    if (mat(1, 2) /= "r1c2") error stop 16
    if (mat(2, 2) /= "r2c2") error stop 17
    if (mat(1, 3) /= "r1c3") error stop 18
    if (mat(2, 3) /= "r2c3") error stop 19

    ! Indexing with loop variables
    do j = 1, 3
        do i = 1, 2
            if (mat(i, j)(1:1) /= "r") error stop 20
            if (mat(i, j)(3:3) /= "c") error stop 21
        end do
    end do

    ! Passing character array to subroutines
    call check_arr(arr)
    call modify_arr(lb)
    if (lb(0) /= "mod0") error stop 22
    if (lb(1) /= "one ") error stop 23
    if (lb(2) /= "mod2") error stop 24

    print *, "ok"
contains
    subroutine check_arr(a)
        character(5), intent(in) :: a(3)
        if (a(1) /= "aXY  ") error stop 25
        if (a(2) /= "abc  ") error stop 26
        if (a(3) /= "hello") error stop 27
    end subroutine

    subroutine modify_arr(b)
        character(4), intent(inout) :: b(0:2)
        b(0) = "mod0"
        b(2) = "mod2"
    end subroutine
end program
