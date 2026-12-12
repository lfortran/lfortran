module finalization_64_m
    implicit none
    integer :: finals = 0, final_values = 0

    type :: Base
        integer :: n = 11
        integer, allocatable :: data(:)
    contains
        final :: finish_base
    end type

    type :: Holder
        class(Base), allocatable :: items(:)
    end type
contains
    impure elemental subroutine finish_base(self)
        type(Base), intent(inout) :: self
        finals = finals + 1
        final_values = final_values + self%n
        if (allocated(self%data)) then
            if (any(self%data /= 5)) error stop 10
        end if
    end subroutine
end module

program finalization_64
    use finalization_64_m
    implicit none
    type(Holder) :: owner, empty
    integer :: i

    allocate(Base :: owner%items(2))
    do i = 1, 2
        allocate(owner%items(i)%data(2))
        owner%items(i)%data = 5
    end do

    owner = empty
    if (finals /= 2 .or. final_values /= 22) error stop 1
    if (allocated(owner%items)) error stop 2
end program
