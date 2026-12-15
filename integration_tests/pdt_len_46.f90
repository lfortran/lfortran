! An allocatable dummy argument with an assumed (*) length type parameter.
! The actual argument is allocatable with a nondeferred length (15.5.2.6:
! deferred-ness must match). ALLOCATE of such a dummy uses an asterisk in the
! type-spec, which "denotes the current value of that assumed type parameter"
! (C939, 9.7.1.1), and SOURCE= also works. Scalar and array dummies.
module pdt_len_46_m
    implicit none
    type :: buf(n)
        integer, len :: n
        integer :: d(n)
    end type
contains
    subroutine make(x, v)
        type(buf(*)), allocatable, intent(inout) :: x
        integer, intent(in) :: v
        if (allocated(x)) deallocate(x)
        allocate(buf(*) :: x)
        x%d = v
    end subroutine

    subroutine make_arr(x, m)
        type(buf(n=*)), allocatable, intent(out) :: x(:)
        integer, intent(in) :: m
        integer :: i
        allocate(buf(n=*) :: x(m))
        do i = 1, m
            x(i)%d = i
        end do
    end subroutine

    subroutine make_src(x)
        type(buf(*)), allocatable, intent(out) :: x
        type(buf(:)), allocatable :: tmp
        integer :: i
        ! tmp gets the dummy's length through a specification inquiry
        allocate(buf(x%n) :: tmp)
        tmp%d = [(10 * i, i = 1, x%n)]
        allocate(x, source=tmp)
    end subroutine

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_46
    use pdt_len_46_m
    implicit none
    type(buf(3)), allocatable :: a
    type(buf(5)), allocatable :: b
    type(buf(2)), allocatable :: arr(:)

    call make(a, 7)
    if (.not. allocated(a)) error stop "a not allocated"
    if (a%n /= 3 .or. size(a%d) /= 3) error stop "a length"
    if (any(a%d /= 7)) error stop "a values"

    call make(b, rt(-1))
    if (b%n /= 5 .or. size(b%d) /= 5) error stop "b length"
    if (any(b%d /= -1)) error stop "b values"
    ! Allocating again through the dummy keeps the declared length
    call make(b, 4)
    if (b%n /= 5 .or. any(b%d /= 4)) error stop "b again"

    call make_arr(arr, rt(4))
    if (size(arr) /= 4) error stop "size(arr)"
    if (arr(1)%n /= 2 .or. size(arr(4)%d) /= 2) error stop "arr length"
    if (any(arr(3)%d /= 3)) error stop "arr(3) values"

    deallocate(b)
    call make_src(b)
    if (b%n /= 5) error stop "b%n from source"
    if (any(b%d /= [10, 20, 30, 40, 50])) error stop "b values from source"
    print *, "ok"
end program
