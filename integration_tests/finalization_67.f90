! Nested scalar allocatable derived-type components finalize in outer-to-inner
! order through the shared allocatable destructor on explicit deallocation and
! scope exit (procedures and BLOCK constructs), while live variables of the main
! program, modules, and SAVE variables release storage without invoking FINAL
! at program termination (F2018 7.5.6.4).
module finalization_67_m
    implicit none
    integer :: part_finals = 0, leaf_finals = 0
    integer :: leaf_values = 0, final_order = 0
    logical :: body_finished = .false.

    type :: Leaf
        integer :: n = 17
        integer, allocatable :: data(:)
    contains
        final :: finish_leaf
    end type

    type :: Part
        type(Leaf), allocatable :: leaf
    contains
        final :: finish_part
    end type

    type :: Envelope
        type(Part), allocatable :: part
    end type

    type(Envelope) :: module_value
contains
    subroutine finish_part(self)
        type(Part), intent(inout) :: self
        if (body_finished) error stop 91
        part_finals = part_finals + 1
        final_order = 10 * final_order + 1
    end subroutine

    subroutine finish_leaf(self)
        type(Leaf), intent(inout) :: self
        if (body_finished) error stop 92
        leaf_finals = leaf_finals + 1
        leaf_values = leaf_values + self%n
        final_order = 10 * final_order + 2
    end subroutine

    subroutine initialize(env)
        class(Envelope), intent(inout) :: env
        allocate(env%part)
        allocate(env%part%leaf)
        allocate(env%part%leaf%data(2))
        env%part%leaf%data = [4, 5]
    end subroutine

    subroutine local_cleanup()
        type(Envelope) :: local
        type(Part), allocatable :: local_alloc
        call initialize(local)
        allocate(local_alloc)
        allocate(local_alloc%leaf)
        allocate(local_alloc%leaf%data(2))
        local_alloc%leaf%data = [1, 2]
        block
            type(Envelope) :: nested
            call initialize(nested)
        end block
        if (part_finals /= 1 .or. leaf_finals /= 1) error stop 10
        if (final_order /= 12) error stop 11
    end subroutine

    subroutine saved_storage()
        type(Envelope), save :: saved
        if (.not. allocated(saved%part)) call initialize(saved)
    end subroutine
end module

program finalization_67
    use finalization_67_m
    implicit none
    type(Envelope) :: source, enclosing, fixed(2)
    type(Envelope), allocatable :: owner, allocated_scalar, allocated_array(:)
    class(Envelope), allocatable :: polymorphic, polymorphic_array(:)
    class(*), allocatable :: erased
    type(Leaf), allocatable :: survivor
    type(Leaf), pointer :: target_ptr
    integer :: i

    call local_cleanup()
    if (part_finals /= 3 .or. leaf_finals /= 3) error stop 1
    if (leaf_values /= 51) error stop 2

    part_finals = 0
    leaf_finals = 0
    leaf_values = 0
    final_order = 0

    call initialize(source)
    allocate(owner, source=source)
    if (part_finals /= 0 .or. leaf_finals /= 0) error stop 3
    source%part%leaf%n = 23
    source%part%leaf%data = 99
    if (owner%part%leaf%n /= 17) error stop 4
    if (sum(owner%part%leaf%data) /= 9) error stop 5

    deallocate(owner)
    if (part_finals /= 1 .or. leaf_finals /= 1) error stop 6
    if (leaf_values /= 17 .or. final_order /= 12) error stop 7

    deallocate(source%part)
    if (part_finals /= 2 .or. leaf_finals /= 2) error stop 8
    if (leaf_values /= 40 .or. final_order /= 1212) error stop 9

    allocate(target_ptr)
    deallocate(target_ptr)
    if (leaf_finals /= 3 .or. leaf_values /= 57) error stop 12

    call saved_storage()
    call saved_storage()
    if (part_finals /= 2 .or. leaf_finals /= 3) error stop 13

    ! Live main-program, module, and SAVE entities must release storage without
    ! invoking FINAL when the program terminates.
    call initialize(enclosing)
    call initialize(module_value)
    allocate(allocated_scalar, allocated_array(2))
    call initialize(allocated_scalar)
    allocate(Envelope :: polymorphic, polymorphic_array(2))
    call initialize(polymorphic)
    do i = 1, 2
        call initialize(fixed(i))
        call initialize(allocated_array(i))
        call initialize(polymorphic_array(i))
    end do
    allocate(Envelope :: erased)
    select type(erased)
    type is(Envelope)
        call initialize(erased)
    end select
    allocate(survivor)
    allocate(survivor%data(2))
    survivor%data = 1
    if (part_finals /= 2 .or. leaf_finals /= 3) error stop 14
    body_finished = .true.
end program
