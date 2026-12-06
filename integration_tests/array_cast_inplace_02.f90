module array_cast_inplace_02_m
    use iso_fortran_env, only: int8, int16
    implicit none
contains
    pure function eye8(n) result(r)
        integer, intent(in) :: n
        integer(int8), allocatable :: r(:,:)
        integer :: i
        allocate(r(n, n))
        r = 0_int8
        do i = 1, n
            r(i, i) = 1_int8
        end do
    end function

    pure function ramp16(n) result(r)
        integer, intent(in) :: n
        integer(int16), allocatable :: r(:)
        integer :: i
        allocate(r(n))
        do i = 1, n
            r(i) = int(i, int16)
        end do
    end function
end module

program array_cast_inplace_02
    ! A converted array that is the result of a function call is given a
    ! temporary even where a converted variable is read in place.
    use array_cast_inplace_02_m
    implicit none
    integer, parameter :: n = 4
    logical :: mask(n, n)
    real :: x(n), y(n)
    integer :: i

    mask = merge(.true., .false., eye8(n) == 1)
    if (count(mask) /= n) error stop "count(mask)"
    do i = 1, n
        if (.not. mask(i, i)) error stop "mask(i, i)"
    end do

    x = abs(ramp16(n) - 0.5)
    if (any(abs(x - [0.5, 1.5, 2.5, 3.5]) > 1e-6)) error stop "x"

    y = [1.0, 2.0, 3.0, 4.0]
    y(2:n) = y(1:n-1) + ramp16(n-1)
    if (any(abs(y - [1.0, 2.0, 4.0, 6.0]) > 1e-6)) error stop "y"

    print *, "PASS"
end program array_cast_inplace_02
