module finalization_62_m
    implicit none
    integer :: finals = 0, finalized_values = 0

    type :: Part
        integer :: n = 7
        integer, allocatable :: data(:)
    contains
        final :: finish
    end type

    type :: Envelope
        type(Part), allocatable :: parts(:)
    end type
contains
    impure elemental subroutine finish(self)
        type(Part), intent(inout) :: self
        finals = finals + 1
        finalized_values = finalized_values + self%n
        if (allocated(self%data)) then
            if (any(self%data /= self%n)) error stop 10
        end if
    end subroutine
end module

program finalization_62
    use finalization_62_m
    implicit none
    type(Envelope) :: source, dest, unalloc_dest
    type(Envelope), allocatable :: owner
    integer :: i

    allocate(source%parts(2))
    source%parts%n = 17
    do i = 1, 2
        allocate(source%parts(i)%data(1))
        source%parts(i)%data = 17
    end do

    allocate(owner, source=source)
    if (finals /= 0 .or. sum(owner%parts%n) /= 34) error stop 1

    source%parts%n = 23
    do i = 1, 2
        source%parts(i)%data = 23
    end do
    if (sum(owner%parts%n) /= 34) error stop 2
    if (owner%parts(1)%data(1) /= 17) error stop 3

    ! Assigning to an unallocated allocatable component must not finalize.
    unalloc_dest = source
    if (finals /= 0 .or. finalized_values /= 0) error stop 4
    if (size(unalloc_dest%parts) /= 2 .or. sum(unalloc_dest%parts%n) /= 46) error stop 5

    ! Assigning over an allocated allocatable component must finalize the
    ! old elements (3 elements with n=5), not the freshly allocated replacement.
    allocate(dest%parts(3))
    dest%parts%n = 5
    do i = 1, 3
        allocate(dest%parts(i)%data(1))
        dest%parts(i)%data = 5
    end do

    dest = source
    if (finals /= 3 .or. finalized_values /= 15) error stop 6
    if (size(dest%parts) /= 2 .or. sum(dest%parts%n) /= 46) error stop 7
    if (dest%parts(1)%data(1) /= 23) error stop 8

    deallocate(owner)
    if (finals /= 5 .or. finalized_values /= 49) error stop 9
    deallocate(dest%parts, unalloc_dest%parts, source%parts)
    if (finals /= 11 .or. finalized_values /= 187) error stop 11
end program
