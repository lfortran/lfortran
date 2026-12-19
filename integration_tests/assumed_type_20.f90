! A scalar that is allocatable or a pointer, passed to a non-bind(c)
! type(*) assumed-rank dummy, gives the address of its data, like a
! normal scalar does. The address of the data was loaded twice, so
! the descriptor had the value of the scalar as its base address.
module assumed_type_20_m
    implicit none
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

    print *, "ok"
end program
