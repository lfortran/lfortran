program allocated_member_02
    implicit none
    type :: lamp_t
        real, allocatable :: power
    end type
    type(lamp_t) :: lamps(3)
    integer :: k

    k = 2
    allocate(lamps(k)%power)
    allocate(lamps(k)%power)  ! Error: double allocation of a scalar component
    print *, allocated(lamps(k)%power)
end program
