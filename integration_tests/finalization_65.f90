module finalization_65_m
    implicit none
    integer :: events = 0

    type :: Parent
        integer :: n = 17
    contains
        final :: parent_final
    end type

    type :: Leaf
        integer, allocatable :: data(:)
    contains
        final :: leaf_final
    end type

    type, extends(Parent) :: Child
        type(Leaf), allocatable :: leaf
    contains
        final :: child_final
    end type

    type :: Envelope
        type(Child), allocatable :: parts(:)
    end type

    type :: Parent1D
        integer :: n = 17
    contains
        final :: parent1d_final
    end type

    type, extends(Parent1D) :: Child1D
        type(Leaf), allocatable :: leaf
    contains
        final :: child1d_final
    end type

contains

    impure elemental subroutine child_final(self)
        type(Child), intent(inout) :: self
        events = 10 * events + 2
    end subroutine

    impure elemental subroutine parent_final(self)
        type(Parent), intent(inout) :: self
        events = 10 * events + 1
    end subroutine

    impure elemental subroutine leaf_final(self)
        type(Leaf), intent(inout) :: self
        if (any(self%data /= 5)) error stop 10
        events = 10 * events + 3
    end subroutine

    subroutine child1d_final(self)
        type(Child1D), intent(inout) :: self(:)
        if (size(self) /= 2) error stop 20
        events = 10 * events + 4
    end subroutine

    subroutine parent1d_final(self)
        type(Parent1D), intent(inout) :: self(:)
        if (size(self) /= 2) error stop 21
        if (self(1)%n /= 11 .or. self(2)%n /= 22) error stop 22
        events = 10 * events + 5
    end subroutine

    subroutine test_local_fixed()
        type(Child) :: local_fixed(2)
        integer :: i
        do i = 1, 2
            allocate(local_fixed(i)%leaf)
            allocate(local_fixed(i)%leaf%data(3))
            local_fixed(i)%leaf%data = 5
        end do
    end subroutine

    subroutine test_local_alloc()
        type(Child), allocatable :: local_alloc(:)
        integer :: i
        allocate(local_alloc(2))
        do i = 1, 2
            allocate(local_alloc(i)%leaf)
            allocate(local_alloc(i)%leaf%data(3))
            local_alloc(i)%leaf%data = 5
        end do
    end subroutine

    subroutine test_local_1d_final()
        type(Child1D), allocatable :: arr(:)
        integer :: i
        allocate(arr(2))
        arr(1)%n = 11
        arr(2)%n = 22
        do i = 1, 2
            allocate(arr(i)%leaf)
            allocate(arr(i)%leaf%data(3))
            arr(i)%leaf%data = 5
        end do
    end subroutine

end module

program finalization_65
    use finalization_65_m
    implicit none
    type(Envelope) :: source
    type(Envelope), allocatable :: owner
    type(Child1D), allocatable :: arr1d(:)
    integer :: i

    allocate(source%parts(2))
    do i = 1, 2
        allocate(source%parts(i)%leaf)
        allocate(source%parts(i)%leaf%data(3))
        source%parts(i)%leaf%data = 5
    end do

    allocate(owner, source=source)
    if (events /= 0) error stop 1

    ! Explicit deallocate of scalar container with allocatable array component
    deallocate(owner)
    if (events /= 223311) error stop 2

    ! Explicit deallocate of allocatable array component directly
    events = 0
    deallocate(source%parts)
    if (events /= 223311) error stop 3

    ! Local fixed-size array finalized at scope exit
    events = 0
    call test_local_fixed()
    if (events /= 223311) error stop 4

    ! Local allocatable array finalized at scope exit
    events = 0
    call test_local_alloc()
    if (events /= 223311) error stop 5

    ! Rank-1 non-elemental FINAL on extended type array: local scope exit
    events = 0
    call test_local_1d_final()
    if (events /= 4335) error stop 6

    ! Rank-1 non-elemental FINAL on extended type array: explicit deallocate
    allocate(arr1d(2))
    arr1d(1)%n = 11
    arr1d(2)%n = 22
    do i = 1, 2
        allocate(arr1d(i)%leaf)
        allocate(arr1d(i)%leaf%data(3))
        arr1d(i)%leaf%data = 5
    end do
    events = 0
    deallocate(arr1d)
    if (events /= 4335) error stop 7
end program
