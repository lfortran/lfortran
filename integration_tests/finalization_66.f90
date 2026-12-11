module finalization_66_m
    implicit none
    integer :: finalized = 0, last_finalized = 0
    integer :: other_finalized = 0, last_other = 0
    type, abstract :: Base
    end type
    type, extends(Base) :: Child
        integer :: n = 7
    contains
        final :: finish
    end type
    type, extends(Base) :: Other
        integer :: k = 13
    contains
        final :: finish_other
    end type
    type :: Envelope
        class(Base), allocatable :: part
    end type
contains
    subroutine finish(self)
        type(Child), intent(inout) :: self
        finalized = finalized + 1
        last_finalized = self%n
    end subroutine
    subroutine finish_other(self)
        type(Other), intent(inout) :: self
        other_finalized = other_finalized + 1
        last_other = self%k
    end subroutine
end module
program finalization_66
    use finalization_66_m
    implicit none
    type(Envelope) :: source, destination, empty
    integer :: before, before_other

    ! 1. Allocated destination overwritten by allocated source of same dynamic type
    allocate(Child :: source%part)
    allocate(Child :: destination%part)
    select type(part => destination%part)
    type is (Child)
        part%n = 99
    end select
    before = finalized
    destination = source
    if (finalized /= before + 1) error stop 1
    if (last_finalized /= 99) error stop 4
    select type(part => source%part)
    type is (Child)
        part%n = 41
    end select
    select type(part => destination%part)
    type is (Child)
        if (part%n /= 7) error stop 2
    end select
    before = finalized
    deallocate(source%part, destination%part)
    if (finalized /= before + 2) error stop 3

    ! 2. Unallocated destination assigned from allocated source (no finalizer call)
    allocate(Child :: source%part)
    select type(part => source%part)
    type is (Child)
        part%n = 21
    end select
    before = finalized
    destination = source
    if (finalized /= before) error stop 5
    select type(part => destination%part)
    type is (Child)
        if (part%n /= 21) error stop 6
    class default
        error stop 7
    end select

    ! 3. Different dynamic type: Other overwrites Child (finalizes old Child)
    deallocate(source%part)
    allocate(Other :: source%part)
    select type(part => source%part)
    type is (Other)
        part%k = 55
    end select
    before = finalized
    before_other = other_finalized
    destination = source
    if (finalized /= before + 1) error stop 8
    if (last_finalized /= 21) error stop 9
    if (other_finalized /= before_other) error stop 10
    select type(part => destination%part)
    type is (Other)
        if (part%k /= 55) error stop 11
    class default
        error stop 12
    end select

    ! 4. Self-assignment: preserves content without use-after-free or leak
    destination = destination
    select type(part => destination%part)
    type is (Other)
        if (part%k /= 55) error stop 15
    class default
        error stop 16
    end select

    ! 5. Unallocated source overwrites allocated destination (finalizes and deallocates)
    before_other = other_finalized
    destination = empty
    if (other_finalized /= before_other + 1) error stop 17
    if (last_other /= 55) error stop 18
    if (allocated(destination%part)) error stop 19
end program
