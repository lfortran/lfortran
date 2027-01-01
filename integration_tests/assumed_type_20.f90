! A scalar that is allocatable or a pointer, passed to a non-bind(c)
! type(*) assumed-rank dummy, gives the address of its data, like a
! normal scalar does. For a variable, the address of the data was
! loaded twice, so the descriptor had the value of the scalar as its
! base address. A component must still be reached through the address
! of the pointer.
module assumed_type_20_m
    implicit none
    type :: pair
        integer :: a, b
    end type
    type :: holder
        integer, pointer :: p => null()
        integer, allocatable :: q
        type(pair), pointer :: s => null()
    end type
    interface
        subroutine at20_set(a) bind(c, name="at20_set")
            type(*), intent(inout) :: a(..)
        end subroutine
    end interface
contains
    subroutine fwd(a)
        type(*), intent(inout) :: a(..)
        call at20_set(a)
    end subroutine
end module

program assumed_type_20
    use assumed_type_20_m
    implicit none
    integer :: j
    integer, allocatable :: k
    integer, pointer :: q
    type(holder) :: h

    j = 0
    call fwd(j)
    if (j /= 42) error stop 1

    allocate(k)
    k = 0
    call fwd(k)
    if (k /= 42) error stop 2

    allocate(q)
    q = 0
    call fwd(q)
    if (q /= 42) error stop 3
    deallocate(q)

    allocate(h%p, h%q, h%s)
    h%p = 0
    h%q = 0
    h%s = pair(0, 7)
    call fwd(h%p)
    if (h%p /= 42) error stop 4
    call fwd(h%s)
    if (h%s%a /= 42 .or. h%s%b /= 7) error stop 5
    call fwd(h%q)
    if (h%q /= 42) error stop 6
    deallocate(h%p, h%s)

    print *, "ok"
end program
