! Intrinsic assignment to allocatables with deferred lengths (10.2.1.3). An
! unallocated variable is allocated with the expression's length. An
! allocated variable is reallocated when the lengths (or, for an array, the
! shapes) differ, and keeps its allocation and bounds when they agree. A scalar
! assigned to an array keeps the array's bounds even when the length changes.
module pdt_len_49_m
    implicit none
    type :: seq(n)
        integer, len :: n
        integer :: v(n)
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    subroutine set(x, m, base)
        type(seq(*)), intent(inout) :: x
        integer, intent(in) :: m, base
        integer :: i
        if (x%n /= m) error stop "set: wrong length"
        x%v = [(base + i, i = 1, m)]
    end subroutine
end module

program pdt_len_49
    use pdt_len_49_m
    implicit none
    type(seq(:)), allocatable :: a, arr(:)
    type(seq(3)) :: s3, t3(2)
    type(seq(5)) :: s5, t5(4)
    integer :: i

    call set(s3, 3, 0)
    call set(s5, 5, 100)

    ! Allocation on assignment
    if (allocated(a)) error stop "a allocated"
    a = s3
    if (.not. allocated(a)) error stop "a not allocated by assignment"
    if (a%n /= 3 .or. any(a%v /= [1, 2, 3])) error stop "a = s3"

    ! Reallocation when the length differs
    a = s5
    if (a%n /= 5 .or. any(a%v /= [101, 102, 103, 104, 105])) error stop "a = s5"

    ! Same length: the value changes, the length does not
    s5%v = -1
    a = s5
    if (a%n /= 5 .or. any(a%v /= -1)) error stop "a = s5 again"

    ! Arrays: allocated with the shape and lower bounds of the expression
    do i = 1, 2
        call set(t3(i), 3, 10 * i)
    end do
    arr = t3
    if (size(arr) /= 2 .or. arr(1)%n /= 3) error stop "arr = t3"
    if (any(arr(2)%v /= [21, 22, 23])) error stop "arr(2)%v"

    ! Same shape and length: the bounds of the variable are kept
    deallocate(arr)
    allocate(seq(3) :: arr(0:1))
    arr = t3
    if (lbound(arr, 1) /= 0) error stop "bounds not kept"
    if (any(arr(1)%v /= [21, 22, 23])) error stop "arr(1)%v after same-shape assignment"

    ! Different length: reallocated with the bounds of the expression
    do i = 1, 4
        call set(t5(i), 5, i)
    end do
    arr = t5
    if (lbound(arr, 1) /= 1 .or. size(arr) /= 4) error stop "arr = t5 bounds"
    if (arr(4)%n /= 5 .or. any(arr(4)%v /= [5, 6, 7, 8, 9])) error stop "arr = t5 values"

    ! A scalar with another length: same bounds as before, new length
    deallocate(arr)
    allocate(seq(5) :: arr(-1:1))
    arr = s3
    if (lbound(arr, 1) /= -1 .or. ubound(arr, 1) /= 1) error stop "scalar to array bounds"
    do i = -1, 1
        if (arr(i)%n /= 3) error stop "scalar to array length"
        if (any(arr(i)%v /= [1, 2, 3])) error stop "scalar to array values"
    end do

    ! Self assignment leaves the value alone
    a = a
    if (a%n /= 5 .or. any(a%v /= -1)) error stop "a = a"

    ! The runtime length of an automatic object reaches the variable
    call from_automatic(rt(6))
    print *, "ok"
contains
    subroutine from_automatic(m)
        integer, intent(in) :: m
        type(seq(m)) :: tmp
        call set(tmp, m, 0)
        a = tmp
        if (a%n /= m .or. a%v(m) /= m) error stop "a = automatic"
    end subroutine
end program
