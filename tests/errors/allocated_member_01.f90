program allocated_member_01
    implicit none
    type :: shelf_t
        integer, allocatable :: books(:)
    end type
    type(shelf_t) :: shelf

    allocate(shelf%books(2))
    allocate(shelf%books(5))  ! Error: double allocation of an array component
    print *, size(shelf%books)
end program
