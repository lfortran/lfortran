! reduce(array, operation, mask=...) with `mask` given by keyword and no `dim`
module intrinsic_reduce_03_m
    implicit none
    type :: t
        integer :: a(2)
    end type
contains
    pure integer function iadd(x, y)
        integer, intent(in) :: x, y
        iadd = x + y
    end function

    pure function tadd(x, y) result(r)
        type(t), intent(in) :: x, y
        type(t) :: r
        r%a = x%a + y%a
    end function
end module

program intrinsic_reduce_03
    use intrinsic_reduce_03_m
    implicit none
    integer :: arr(3), grid(2, 3), s
    logical :: keep(3), gkeep(2, 3)
    type(t) :: ta(3), ts

    arr = [1, 2, 3]
    keep = [.true., .false., .true.]
    s = reduce(arr, iadd, mask=keep)
    if (s /= 4) error stop 1
    s = reduce(arr, iadd, mask=[.false., .true., .true.])
    if (s /= 5) error stop 2
    s = reduce(arr, mask=arr > 1, operation=iadd)
    if (s /= 5) error stop 3

    grid = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    gkeep = mod(grid, 2) == 0
    s = reduce(grid, iadd, mask=gkeep)
    if (s /= 12) error stop 4

    ta(1)%a = [1, 10]
    ta(2)%a = [2, 20]
    ta(3)%a = [3, 30]
    ts = reduce(ta, tadd, mask=keep)
    if (any(ts%a /= [4, 40])) error stop 5
    print *, s, ts%a
end program
