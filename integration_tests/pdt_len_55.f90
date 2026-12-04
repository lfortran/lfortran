! MOVE_ALLOC between allocatables with deferred lengths (16.9.147): each
! nondeferred parameter of TO equals that of FROM; afterwards TO has the
! allocation, type parameters and value that FROM had, and FROM is
! deallocated. A previous allocation of TO with another length is dropped.
module pdt_len_55_m
    implicit none
    type :: chunk(n)
        integer, len :: n
        integer :: d(n)
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_55
    use pdt_len_55_m
    implicit none
    type(chunk(:)), allocatable :: a, b, x(:), y(:)
    integer :: i

    allocate(chunk(rt(3)) :: a)
    a%d = [1, 2, 3]
    call move_alloc(a, b)
    if (allocated(a)) error stop "a still allocated"
    if (.not. allocated(b)) error stop "b not allocated"
    if (b%n /= 3 .or. any(b%d /= [1, 2, 3])) error stop "b after move_alloc"

    ! TO already allocated with another length
    allocate(chunk(rt(5)) :: a)
    a%d = 5
    call move_alloc(a, b)
    if (b%n /= 5 .or. any(b%d /= 5)) error stop "b after second move_alloc"
    if (allocated(a)) error stop "a allocated after second move_alloc"

    ! Arrays keep bounds, length and values
    allocate(chunk(2) :: x(0:3))
    do i = 0, 3
        x(i)%d = [i, i * i]
    end do
    call move_alloc(x, y)
    if (allocated(x)) error stop "x still allocated"
    if (lbound(y, 1) /= 0 .or. ubound(y, 1) /= 3) error stop "y bounds"
    if (y(3)%n /= 2 .or. any(y(3)%d /= [3, 9])) error stop "y(3)"

    ! An unallocated FROM leaves TO unallocated
    call move_alloc(x, y)
    if (allocated(y)) error stop "y allocated from an unallocated x"
    print *, "ok"
end program
