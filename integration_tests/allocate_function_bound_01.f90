! Bounds of an ALLOCATE statement that call a function: the function is called
! when the statement is executed, and not again when the array is used, also
! with --fast.
module allocate_function_bound_01_types
    implicit none
    type :: store_t
        integer :: n = 0
    contains
        procedure :: length => store_length
    end type
contains
    pure integer function store_length(self)
        class(store_t), intent(in) :: self
        store_length = self%n
    end function
end module

module allocate_function_bound_01_work
    use allocate_function_bound_01_types, only: store_t
    implicit none
    integer :: extra = 2
    integer :: calls = 0
contains
    integer function counted(k)
        integer, intent(in) :: k
        calls = calls + 1
        counted = k + extra
    end function

    ! What the function returns changes before and after the allocation.
    subroutine changed_state(k, total, extent)
        integer, intent(in) :: k
        integer, intent(out) :: total, extent
        integer, allocatable :: a(:)
        extra = 7
        allocate(a(counted(k)))
        extra = 40
        a(:) = 1
        total = sum(a)
        extent = size(a)
    end subroutine

    ! A lower bound. How often the function is called for one is not tested.
    subroutine lower_bound(k, first, last)
        integer, intent(in) :: k
        integer, intent(out) :: first, last
        integer, allocatable :: a(:)
        extra = 1
        allocate(a(counted(k):6))
        extra = 3
        first = lbound(a, 1)
        last = ubound(a, 1)
    end subroutine

    ! An allocation that is not executed calls nothing.
    subroutine not_executed(k, wanted)
        integer, intent(in) :: k
        logical, intent(in) :: wanted
        integer, allocatable :: a(:)
        if (wanted) then
            allocate(a(counted(k)))
            a(:) = 0
        end if
    end subroutine

    subroutine in_associate(s, total)
        class(store_t), intent(in) :: s
        integer, intent(out) :: total
        integer, allocatable :: a(:, :)
        integer :: i, j
        associate (m => s%n + 1)
            allocate(a(2, s%length()))
            do j = 1, size(a, 2)
                do i = 1, 2
                    a(i, j) = i*j*m
                end do
            end do
        end associate
        total = sum(a)
    end subroutine

    subroutine in_block(s, total)
        class(store_t), intent(in) :: s
        integer, intent(out) :: total
        integer, allocatable :: a(:)
        block
            allocate(a(s%length()))
            a(:) = 5
        end block
        total = sum(a)
    end subroutine
end module

program allocate_function_bound_01
    use allocate_function_bound_01_types, only: store_t
    use allocate_function_bound_01_work
    implicit none
    type(store_t) :: s
    integer :: total, extent

    call changed_state(1, total, extent)
    if (total /= 8) error stop
    if (extent /= 8) error stop
    if (calls /= 1) error stop

    call lower_bound(2, total, extent)
    if (total /= 3) error stop
    if (extent /= 6) error stop

    calls = 0
    call not_executed(4, .false.)
    if (calls /= 0) error stop
    call not_executed(4, .true.)
    if (calls /= 1) error stop

    s%n = 3
    call in_associate(s, total)
    if (total /= 72) error stop
    call in_block(s, total)
    if (total /= 15) error stop
    print *, "ok"
end program
