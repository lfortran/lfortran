module m_types_274
    implicit none

    type wrapper_type
        type(inner_type), pointer :: d => null()
    end type wrapper_type

    type entry_type
        type(wrapper_type) :: area = wrapper_type()
        type(wrapper_type) :: explicit_null = wrapper_type(null())
        type(entry_type), pointer :: next => null()
    end type entry_type

    type nested_entry_type
        type(entry_type) :: inner_entry = entry_type()
    end type nested_entry_type

    type inner_type
        integer :: val = 7
        type(entry_type), pointer :: pool => null()
    end type inner_type
end module m_types_274

module m_alloc_274
    use m_types_274
    implicit none
contains
    subroutine make_entry(p)
        type(entry_type), pointer :: p
        allocate(p)
    end subroutine make_entry
end module m_alloc_274

program derived_types_274
    use m_types_274
    use m_alloc_274
    implicit none

    type(entry_type) :: local_e
    type(nested_entry_type) :: nested_e
    type(entry_type), pointer :: p => null()

    if (associated(local_e%area%d)) error stop 1
    if (associated(local_e%explicit_null%d)) error stop 2
    if (associated(local_e%next)) error stop 3

    if (associated(nested_e%inner_entry%area%d)) error stop 4
    if (associated(nested_e%inner_entry%explicit_null%d)) error stop 5

    call make_entry(p)
    if (.not. associated(p)) error stop 6
    if (associated(p%area%d)) error stop 7
    if (associated(p%explicit_null%d)) error stop 8
    if (associated(p%next)) error stop 9

    allocate(p%area%d)
    if (.not. associated(p%area%d)) error stop 10
    if (p%area%d%val /= 7) error stop 11
    if (associated(p%area%d%pool)) error stop 12
    p%area%d%pool => p
    if (.not. associated(p%area%d%pool, p)) error stop 13

    deallocate(p%area%d)
    deallocate(p)
    print *, "ok"
end program derived_types_274
