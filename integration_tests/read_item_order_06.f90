program read_item_order_06
! After an error the later items are not evaluated: here their subscripts are
! constants that are not in the bounds of the array
implicit none
integer :: w(3), a(3)
integer, allocatable :: v(:)
w = 0
a = 0
allocate(v(3))
v = 0
call s(w, a, 3)
if (any(w /= 0) .or. any(a /= 0)) error stop
call t(v)
if (any(v /= 0)) error stop
contains
    subroutine s(w, a, m)
        integer, intent(inout) :: w(:)
        integer, intent(in) :: m
        integer, intent(inout) :: a(m)
        integer :: n, i, ios
        character(5) :: line
        line = 'x'
        read(line, *, iostat=ios) n, w(5)
        if (ios <= 0) error stop
        read(line, *, iostat=ios) n, (w(i), i=1,5)
        if (ios <= 0) error stop
        read(line, *, iostat=ios) n, a(5)
        if (ios <= 0) error stop
        read(line, *, iostat=ios) n, (a(i), i=1,5)
        if (ios <= 0) error stop
    end subroutine

    subroutine t(v)
        integer, allocatable, intent(inout) :: v(:)
        integer :: n, i, ios
        character(5) :: line
        line = 'x'
        read(line, *, iostat=ios) n, v(5)
        if (ios <= 0) error stop
        read(line, *, iostat=ios) n, (v(i), i=1,5)
        if (ios <= 0) error stop
    end subroutine
end program
