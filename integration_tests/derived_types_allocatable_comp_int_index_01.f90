program derived_types_allocatable_comp_int_index_01
    implicit none

    type :: item
        integer :: x
    end type

    type :: holder
        integer, allocatable :: v(:)
        type(item), allocatable :: w(:)
    end type

    type(holder) :: arr(2)
    integer :: z(3)
    integer(8) :: i8
    real :: r

    allocate(arr(1)%v(3), arr(2)%v(3))
    arr(1)%v = [7, 8, 9]
    arr(2)%v = [10, 11, 12]

    allocate(arr(1)%w(3), arr(2)%w(3))
    arr(1)%w(1)%x = 1
    arr(1)%w(2)%x = 2
    arr(1)%w(3)%x = 3
    arr(2)%w(1)%x = 4
    arr(2)%w(2)%x = 5
    arr(2)%w(3)%x = 6

    i8 = 1_8
    r = 1.2

    z = arr(int(i8))%v
    if (any(z /= [7, 8, 9])) error stop

    z = arr(int(r))%v
    if (any(z /= [7, 8, 9])) error stop

    r = 1.8
    z = arr(nint(r))%v
    if (any(z /= [10, 11, 12])) error stop

    z = arr(int(nint(r)))%v
    if (any(z /= [10, 11, 12])) error stop

    z = arr(int(i8))%w%x
    if (any(z /= [1, 2, 3])) error stop

    r = 1.2
    z = arr(int(r))%w%x
    if (any(z /= [1, 2, 3])) error stop

    r = 1.8
    z = arr(nint(r))%w%x
    if (any(z /= [4, 5, 6])) error stop

    if (sum(arr(int(i8))%w%x) /= 6) error stop
    if (sum(arr(nint(r))%w%x) /= 15) error stop

    print *, arr(int(i8))%w%x
end program
