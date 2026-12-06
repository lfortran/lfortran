! Allocatable arrays allocated by shape only. With a constant length every
! element's length-dependent component has the declared size. With a kind
! parameter and an allocatable component, every element's component starts
! unallocated (9.7.1.3), can be given a different size per element, is
! reallocated on assignment, and can be allocated with SOURCE=.
module pdt_len_58_m
    use iso_fortran_env, only: real32, real64
    implicit none
    type :: t_matrix(k, rows)
        integer, kind :: k
        integer, len :: rows
        real(k) :: values(rows)
    end type
    type :: kvec(k)
        integer, kind :: k
        real(k), allocatable :: arr(:)
    end type
end module

program pdt_len_58
    use pdt_len_58_m
    implicit none
    integer, parameter :: rr = 3
    type(t_matrix(k=real32, rows=rr)), allocatable :: m(:)
    type(kvec(real64)), allocatable :: arrs(:)
    integer :: i, j, dims

    dims = 4 + command_argument_count()
    allocate(m(dims))
    if (size(m) /= 4) error stop "size(m)"
    do i = 1, dims
        if (m(i)%rows /= rr) error stop "m(i)%rows"
        if (size(m(i)%values) /= rr) error stop "size(m(i)%values)"
        m(i)%values = 0.0
        m(i)%values(1) = i
    end do
    if (m(4)%values(1) /= 4.0 .or. sum(m(2)%values) /= 2.0) error stop "m values"
    if (kind(m(1)%values) /= real32) error stop "kind(m(1)%values)"

    allocate(arrs(10))
    do i = 1, 10
        if (allocated(arrs(i)%arr)) error stop "component allocated after shape-only allocate"
    end do
    do i = 1, 10
        arrs(i)%arr = [(j * 1.0_real64, j = 1, i)]
    end do
    do i = 1, 10
        if (size(arrs(i)%arr) /= i) error stop "size(arrs(i)%arr)"
        if (arrs(i)%arr(i) /= i) error stop "arrs(i)%arr(i)"
    end do
    ! Reallocation on assignment changes the size
    arrs(3)%arr = [1.0_real64]
    if (size(arrs(3)%arr) /= 1) error stop "arrs(3) reallocated"

    deallocate(arrs(5)%arr)
    allocate(arrs(5)%arr, source=[(j * 2.0_real64, j = 1, 7)])
    if (size(arrs(5)%arr) /= 7 .or. arrs(5)%arr(7) /= 14.0_real64) error stop "arrs(5) source"
    if (kind(arrs(5)%arr) /= real64) error stop "kind(arrs(5)%arr)"
    print *, "ok"
end program
