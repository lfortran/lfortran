! An elemental function whose result length is a specification inquiry on its
! dummy (C15121 permits that), applied to arrays. The result is assigned to an
! array with the same fixed length, and to an allocatable array with a deferred
! length, which is reallocated to the length and shape of the expression on
! every assignment (10.2.1.3). Each call must use its own argument's length.
module pdt_len_54_m
    implicit none
    type :: vector(dim)
        integer, len :: dim = 1
        real :: value
        real :: other(dim)
    end type
contains
    elemental function scaled(var, f) result(res)
        type(vector(*)), intent(in) :: var
        real, intent(in) :: f
        type(vector(var%dim)) :: res
        res%value = f * var%value
        res%other = f * var%other
    end function

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_54
    use pdt_len_54_m
    implicit none
    type(vector(3)) :: a3(2), ra(2)
    type(vector(4)) :: a4(3)
    type(vector(:)), allocatable :: r(:)
    integer :: i

    do i = 1, 2
        a3(i)%value = i
        a3(i)%other = [1.0, 2.0, 3.0] * i
    end do
    do i = 1, 3
        a4(i)%value = -i
        a4(i)%other = 1.0
    end do

    ra = scaled(a3, 2.0)
    if (ra(2)%value /= 4.0 .or. any(ra(2)%other /= [4.0, 8.0, 12.0])) error stop "ra"

    r = scaled(a4, 0.5)
    if (size(r) /= 3 .or. r(1)%dim /= 4) error stop "r from a4"
    if (r(3)%value /= -1.5 .or. any(r(2)%other /= 0.5)) error stop "r values from a4"

    r = scaled(a3, 1.0)
    if (size(r) /= 2 .or. r(2)%dim /= 3) error stop "r from a3: must not keep length 4"
    if (any(r(2)%other /= [2.0, 4.0, 6.0])) error stop "r values from a3"

    r = scaled(a4(rt(1):rt(2)), 3.0)
    if (size(r) /= 2 .or. r(1)%dim /= 4) error stop "r from a4 section"
    if (r(2)%value /= -6.0) error stop "r value from a4 section"

    ! Scalar arguments give a scalar result
    ra(1) = scaled(a3(1), 10.0)
    if (ra(1)%value /= 10.0 .or. ra(1)%other(3) /= 30.0) error stop "scalar call"
    print *, "ok"
end program
