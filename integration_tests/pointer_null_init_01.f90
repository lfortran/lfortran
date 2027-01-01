! A pointer to a derived type with a null() initializer in a procedure has the
! SAVE attribute: it keeps its association between calls
module pointer_null_init_01_mod
    implicit none
    type :: item
        integer :: k = 0
        integer, allocatable :: a(:)
    end type
    type, extends(item) :: item2
        type(item2), pointer :: next => null()
    end type
contains
    recursive subroutine count(k, n)
        integer, intent(in) :: k
        integer, intent(out) :: n
        type(item), pointer :: q => null()
        if (.not. associated(q)) allocate(q)
        q%k = q%k + 1
        if (k > 1) call count(k - 1, n)
        n = q%k
        if (k == 0) deallocate(q)
    end subroutine

    subroutine push(k, total)
        integer, intent(in) :: k
        integer, intent(out) :: total
        type(item2), pointer :: head => null()
        type(item2), pointer :: p
        allocate(p)
        p%k = k
        p%next => head
        head => p
        total = 0
        do while (associated(p))
            total = total*10 + p%k
            p => p%next
        end do
        if (k < 3) return
        do while (associated(head))
            p => head%next
            deallocate(head)
            head => p
        end do
    end subroutine

    integer function arrays(k, x)
        integer, intent(in) :: k
        type(item), target, intent(in) :: x(:)
        type(item), pointer :: pa(:) => null(), pb(:, :) => null()
        if (associated(pa) .neqv. k > 1) error stop
        if (associated(pb) .neqv. k > 1) error stop
        if (k == 1) then
            pa => x(2:)
            allocate(pb(2, 3))
        end if
        arrays = size(pa) + size(pb)
        if (k == 3) deallocate(pb)
    end function
end module

program pointer_null_init_01
    use pointer_null_init_01_mod
    implicit none
    type(item), target :: x(3)
    integer :: i, n
    call count(3, n)
    if (n /= 3) error stop
    call count(2, n)
    if (n /= 5) error stop
    call count(0, n)
    if (n /= 6) error stop
    call push(1, n)
    if (n /= 1) error stop
    call push(2, n)
    if (n /= 21) error stop
    call push(3, n)
    if (n /= 321) error stop
    do i = 1, 3
        if (arrays(i, x) /= 8) error stop
    end do
end program
