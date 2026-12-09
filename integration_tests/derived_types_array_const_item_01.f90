module derived_types_array_const_item_01_mod
    implicit none
    type :: entry_t
        integer :: id
        character(len=10) :: label
    end type
    type(entry_t), parameter :: entries(*) = [ &
        entry_t(1, 'a'), &
        entry_t(2, 'b')  &
    ]
    type :: state_t
        logical :: avail(1:2) = [.true., .false.]
    end type
contains
    logical function check_avail(state, i) result(ok)
        type(state_t), intent(in) :: state
        integer, intent(in) :: i
        ok = state%avail(entries(i)%id)
    end function
end module

program derived_types_array_const_item_01
    use derived_types_array_const_item_01_mod, only: state_t, check_avail
    implicit none
    type(state_t) :: s
    if (.not. check_avail(s, 1)) error stop 1
    if (check_avail(s, 2)) error stop 2
    print *, "ok"
end program
