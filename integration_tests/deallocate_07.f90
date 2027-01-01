program deallocate_07
! ALLOCATE, DEALLOCATE and assignment of components must not use more stack on every execution. A list
! of 524288 nodes that a loop deallocated overflowed a stack of 8 MB.
implicit none
integer, parameter :: n = 700000

type :: node_t
    integer :: x = 0
end type

type :: node_ptr_t
    type(node_t), pointer :: p => null()
end type

type :: class_array_t
    class(node_t), allocatable :: c(:)
end type

type :: unlimited_array_t
    class(*), allocatable :: c(:)
end type

call derived_type_pointer()
call real_allocatable()
call unlimited_polymorphic_array()
call unlimited_polymorphic_characters()
call source_unlimited_polymorphic_array()
call assign_class_array_component()
call assign_unlimited_array_component()

contains

    subroutine derived_type_pointer()
        type(node_ptr_t) :: a
        integer :: i, s
        s = 0
        do i = 1, n
            allocate(a%p)
            a%p%x = mod(i, 2)
            s = s + a%p%x
            deallocate(a%p)
            if (associated(a%p)) error stop 1
        end do
        if (s /= n/2) error stop 2
    end subroutine

    subroutine real_allocatable()
        real, allocatable :: r
        integer :: i, s, stat
        s = 0
        do i = 1, n
            allocate(r)
            r = real(mod(i, 2))
            s = s + int(r)
            deallocate(r, stat=stat)
            if (stat /= 0) error stop 3
            if (allocated(r)) error stop 4
        end do
        if (s /= n/2) error stop 5
    end subroutine

    subroutine unlimited_polymorphic_array()
        class(*), pointer :: p(:)
        integer :: i
        do i = 1, n
            allocate(integer :: p(2))
            deallocate(p)
        end do
        if (associated(p)) error stop 6
    end subroutine

    subroutine unlimited_polymorphic_characters()
        class(*), allocatable :: p(:)
        integer :: i
        do i = 1, n
            allocate(character(2) :: p(1))
            deallocate(p)
        end do
        if (allocated(p)) error stop 7
    end subroutine

    subroutine source_unlimited_polymorphic_array()
        class(*), allocatable :: a(:), p(:)
        integer :: i
        allocate(a, source=[3, 4])
        do i = 1, n
            allocate(p, source=a)
            if (i < n) deallocate(p)
        end do
        select type (p)
        type is (integer)
            if (any(p /= [3, 4])) error stop 8
        class default
            error stop 9
        end select
    end subroutine

    subroutine assign_class_array_component()
        type(class_array_t) :: a, b
        integer :: i, s
        allocate(a%c(2))
        a%c(1)%x = 3
        a%c(2)%x = 4
        s = 0
        do i = 1, n
            b = a
            s = s + b%c(2)%x - b%c(1)%x
            deallocate(b%c)
        end do
        if (s /= n) error stop 10
    end subroutine

    subroutine assign_unlimited_array_component()
        type(unlimited_array_t) :: a, b
        integer :: i, s
        allocate(a%c, source=[3, 4])
        s = 0
        do i = 1, n
            b = a
            s = s + size(b%c)
            deallocate(b%c)
        end do
        if (s /= 2*n) error stop 11
    end subroutine

end program
