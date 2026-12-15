! Allocatable components with deferred lengths inside other types. Intrinsic
! assignment of the container allocates each such component "with the same
! dynamic type and type parameters as the component of the value of expr"
! (10.2.1.3), so y = x is a deep copy. A character(:) component and an
! allocatable array component of a deferred-length type are copied the same way.
module pdt_len_51_m
    implicit none
    type :: blob(n)
        integer, len :: n
        integer :: d(n)
    end type
    type :: holder
        type(blob(:)), allocatable :: one
        type(blob(:)), allocatable :: many(:)
        character(len=:), allocatable :: name
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_51
    use pdt_len_51_m
    implicit none
    type(holder) :: x, y
    type(holder), allocatable :: hs(:)
    integer :: i

    allocate(blob(rt(3)) :: x%one)
    x%one%d = [1, 2, 3]
    allocate(blob(2) :: x%many(4))
    do i = 1, 4
        x%many(i)%d = [i, -i]
    end do
    x%name = "first"

    y = x
    if (.not. allocated(y%one)) error stop "y%one not allocated"
    if (y%one%n /= 3 .or. any(y%one%d /= [1, 2, 3])) error stop "y%one"
    if (size(y%many) /= 4 .or. y%many(1)%n /= 2) error stop "y%many"
    if (any(y%many(3)%d /= [3, -3])) error stop "y%many(3)%d"
    if (len(y%name) /= 5 .or. y%name /= "first") error stop "y%name"

    ! The copy is independent of the original
    x%one%d(1) = 100
    x%many(3)%d = 0
    x%name = "x"
    if (y%one%d(1) /= 1) error stop "y%one aliases x%one"
    if (any(y%many(3)%d /= [3, -3])) error stop "y%many aliases x%many"
    if (y%name /= "first") error stop "y%name aliases x%name"

    ! Give x components with other lengths and copy again: y's components
    ! are reallocated
    deallocate(x%one, x%many)
    allocate(blob(1) :: x%one)
    x%one%d = 9
    allocate(blob(rt(5)) :: x%many(1))
    x%many(1)%d = 5
    y = x
    if (y%one%n /= 1 .or. y%one%d(1) /= 9) error stop "y%one after realloc"
    if (size(y%many) /= 1 .or. y%many(1)%n /= 5) error stop "y%many after realloc"
    if (sum(y%many(1)%d) /= 25) error stop "y%many values after realloc"
    if (y%name /= "x") error stop "y%name after realloc"

    ! Unallocated components stay unallocated in the copy
    deallocate(x%one)
    y = x
    if (allocated(y%one)) error stop "y%one should be unallocated"

    ! An array of containers
    allocate(hs(2))
    hs(1) = y
    hs(2) = hs(1)
    if (hs(2)%many(1)%n /= 5 .or. allocated(hs(2)%one)) error stop "hs(2)"
    print *, "ok"
end program
