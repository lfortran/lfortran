! ALLOCATE with SOURCE=: the deferred length type parameters and the values
! come from the source (9.7.1.1, 9.7.1.2). The source is a variable, an
! object with a runtime length, or a scalar given for an array object (each
! element gets the source's value). Several objects share one SOURCE=, and an
! array source passes on its bounds.
module pdt_len_44_m
    implicit none
    type :: poly(n)
        integer, len :: n
        real :: c(0:n)
        character(len=n) :: name
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    subroutine runtime_source(m, r)
        integer, intent(in) :: m
        type(poly(:)), allocatable, intent(out) :: r
        type(poly(m)) :: tmp
        integer :: i
        tmp%c = [(real(i), i = 0, m)]
        tmp%name = repeat("x", m)
        allocate(r, source=tmp)
    end subroutine
end module

program pdt_len_44
    use pdt_len_44_m
    implicit none
    type(poly(:)), allocatable :: p, q, r, arr(:)
    type(poly(3)) :: src
    type(poly(1)) :: srcarr(2:3)
    integer :: i

    src%c = [1.0, 2.0, 3.0, 4.0]
    src%name = "cub"

    allocate(p, source=src)
    if (p%n /= 3) error stop "p%n"
    if (lbound(p%c, 1) /= 0 .or. ubound(p%c, 1) /= 3) error stop "p%c bounds"
    if (any(p%c /= [1.0, 2.0, 3.0, 4.0])) error stop "p%c"
    if (p%name /= "cub") error stop "p%name"
    ! The source and the object are independent
    src%c(0) = -1.0
    if (p%c(0) /= 1.0) error stop "p aliases src"

    ! The source length is only known at run time
    call runtime_source(rt(2), r)
    if (r%n /= 2 .or. size(r%c) /= 3) error stop "r%n"
    if (any(r%c /= [0.0, 1.0, 2.0]) .or. r%name /= "xx") error stop "r values"

    ! A scalar source gives every element the same value
    allocate(arr(4), source=r)
    if (size(arr) /= 4) error stop "size(arr)"
    do i = 1, 4
        if (arr(i)%n /= 2) error stop "arr(i)%n"
        if (any(arr(i)%c /= [0.0, 1.0, 2.0])) error stop "arr(i)%c"
        if (arr(i)%name /= "xx") error stop "arr(i)%name"
    end do
    deallocate(p)

    ! Two objects allocated from one source
    allocate(p, q, source=src)
    if (p%n /= 3 .or. q%n /= 3) error stop "shared source n"
    if (p%c(0) /= -1.0 .or. q%c(0) /= -1.0) error stop "shared source values"
    q%c(1) = 100.0
    if (p%c(1) /= 2.0) error stop "p and q alias"

    ! An array source keeps its bounds
    deallocate(arr)
    srcarr(2)%c = [1.0, 2.0]
    srcarr(2)%name = "a"
    srcarr(3)%c = [3.0, 4.0]
    srcarr(3)%name = "b"
    allocate(arr, source=srcarr)
    if (lbound(arr, 1) /= 2 .or. ubound(arr, 1) /= 3) error stop "arr bounds"
    if (arr(2)%n /= 1) error stop "arr%n array source"
    if (arr(3)%name /= "b" .or. arr(3)%c(1) /= 4.0) error stop "arr(3) values"
    if (arr(2)%name /= "a" .or. arr(2)%c(0) /= 1.0) error stop "arr(2) values"
    print *, "ok"
end program
