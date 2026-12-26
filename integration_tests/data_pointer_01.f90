! DATA gives a local pointer of a procedure its initial association once,
! before the first call, as `=> null()` in the declaration does. The pointer
! has the SAVE attribute and keeps its target between calls (#22148).
module data_pointer_01_m
implicit none
type :: node
    integer :: value = 4
end type
contains
    subroutine intrinsic_types(call_number)
        integer, intent(in) :: call_number
        integer, pointer :: cache, unused
        real(8), pointer :: x
        character(3), pointer :: word
        integer :: n
        real(8), target, save :: storage = 2.5d0
        character(3), target, save :: text = 'abc'
        data cache, unused /2*null()/, x, n /null(), 7/
        data word /null()/
        if (associated(unused)) error stop 1
        if (associated(cache) .neqv. call_number > 1) error stop 2
        if (associated(x) .neqv. call_number > 1) error stop 3
        if (associated(word) .neqv. call_number > 1) error stop 4
        if (.not. associated(cache)) then
            allocate(cache)
            cache = 10
            x => storage
            word => text
        end if
        cache = cache + 1
        n = n + 1
        if (cache /= 10 + call_number) error stop 5
        if (n /= 7 + call_number) error stop 6
        if (abs(x - 2.5d0) > 1d-12 .or. word /= 'abc') error stop 7
        if (call_number == 3) deallocate(cache)
    end subroutine

    ! The same with an initialization in the declaration
    subroutine declaration(call_number)
        integer, intent(in) :: call_number
        integer, pointer, save :: cache => null()
        integer, target, save :: storage = 3
        if (associated(cache) .neqv. call_number > 1) error stop 8
        cache => storage
    end subroutine

    recursive subroutine recursion(depth, first)
        integer, intent(in) :: depth
        logical, intent(in) :: first
        integer, pointer :: p
        integer, target, save :: storage = 3
        data p /null()/
        if (associated(p) .eqv. first) error stop 9
        p => storage
        if (depth > 0) call recursion(depth - 1, .false.)
        if (.not. associated(p, storage)) error stop 10
    end subroutine

    subroutine initial_target(call_number)
        integer, intent(in) :: call_number
        integer, target, save :: first = 1, second = 2
        integer, pointer :: p
        data p /first/
        if (p /= min(call_number, 2)) error stop 11
        p => second
    end subroutine

    subroutine data_after_use(call_number)
        integer, intent(in) :: call_number
        integer, pointer :: p
        integer, target, save :: storage = 3
        if (associated(p) .neqv. call_number > 1) error stop 12
        p => storage
        data p /null()/
    end subroutine
end module

program data_pointer_01
use data_pointer_01_m
implicit none
integer :: i
do i = 1, 3
    call intrinsic_types(i)
    call declaration(i)
    call initial_target(i)
    call data_after_use(i)
    block
        integer, pointer :: p
        integer, target, save :: storage = 3
        data p /null()/
        if (associated(p) .neqv. i > 1) error stop 13
        p => storage
    end block
end do
call recursion(2, .true.)
call recursion(1, .false.)
end program
