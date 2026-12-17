program select_type_78
    implicit none
    class(*), allocatable :: x, y
    character(5) :: a(1), b(2)
    integer :: ia(1), ib(2)
    real :: rb(2)

    x = 'hello'
    select type (x)
    type is (character(*))
        a = [x]
        if (a(1) /= 'hello') error stop 1

        b = [x, 'world']
        if (b(1) /= 'hello' .or. b(2) /= 'world') error stop 2

        b = ['world', x]
        if (b(1) /= 'world' .or. b(2) /= 'hello') error stop 3

        call check_char_array([x])
        call check_char_array([x, 'world'])
    class default
        error stop 4
    end select

    y = 42
    select type (y)
    type is (integer)
        ia = [y]
        if (ia(1) /= 42) error stop 5

        ib = [y, 99]
        if (ib(1) /= 42 .or. ib(2) /= 99) error stop 6

        rb = real([y, 99])
        if (abs(rb(1) - 42.0) > 1.0e-6 .or. abs(rb(2) - 99.0) > 1.0e-6) error stop 7
    class default
        error stop 8
    end select

    print *, "ok"

contains

    subroutine check_char_array(arr)
        character(*), intent(in) :: arr(:)
        if (size(arr) < 1) error stop 9
        if (arr(1) /= 'hello') error stop 10
        if (size(arr) == 2) then
            if (arr(2) /= 'world') error stop 11
        end if
    end subroutine

end program select_type_78
