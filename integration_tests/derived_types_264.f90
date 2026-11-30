program derived_types_264
    ! A structure constructor may initialize a TYPE pointer component from a
    ! CLASS pointer actual whose declared type is that component's type (#18703).
    implicit none

    type :: node
        real :: value
        type(node), pointer :: next => null()
    end type

    class(node), pointer :: old
    type(node) :: n

    allocate(old)
    old%value = 1.0
    n = node(2.0, old)

    if (abs(n%value - 2.0) > 1.e-6) error stop
    if (.not. associated(n%next)) error stop

    deallocate(old)
    print *, 'ok'
end program derived_types_264
