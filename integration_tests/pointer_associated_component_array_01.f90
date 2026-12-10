module pointer_associated_component_array_01_m
    implicit none

    type :: base_t
        integer :: x = 0
    end type

    type :: holder_t
        integer, pointer :: c(:) => null()
        integer, allocatable :: al(:)
        class(base_t), pointer :: pc(:) => null()
        class(base_t), allocatable :: pal(:)
    end type

    type :: ham_ptr_t
        integer, pointer :: gbound_k(:,:) => null()
        integer, contiguous, pointer :: gbound_kp(:,:) => null()
    end type

    type :: ham_alloc_t
        integer, allocatable :: gbound_k(:,:)
        integer, contiguous, pointer :: gbound_kp(:,:) => null()
    end type
end module

program pointer_associated_component_array_01
    use pointer_associated_component_array_01_m
    implicit none

    type(holder_t), target :: h
    type(ham_ptr_t), target :: hp
    type(ham_alloc_t), target :: ha
    integer, pointer :: p(:) => null()
    integer, target :: t1(3), t2(3)
    class(base_t), pointer :: cp(:) => null()
    type(base_t), target :: bt1(2), bt2(2)

    t1 = [1, 2, 3]
    t2 = [4, 5, 6]

    ! 1. Unassociated pointer / unallocated allocatable array component targets
    p => t1
    if (associated(p, h%c)) error stop 1
    if (associated(p, h%al)) error stop 2

    ! 2. Associated pointer array component target
    h%c => t1
    p => h%c
    if (.not. associated(p, h%c)) error stop 3
    p => t2
    if (associated(p, h%c)) error stop 4
    nullify(h%c)
    if (associated(p, h%c)) error stop 5
    nullify(p)
    if (associated(p, h%c)) error stop 6

    ! 3. Allocated allocatable array component target
    allocate(h%al(3))
    h%al = [7, 8, 9]
    p => h%al
    if (.not. associated(p, h%al)) error stop 7
    p => t2
    if (associated(p, h%al)) error stop 8

    ! 4. Component-to-component contiguous pointer (pointer target)
    allocate(hp%gbound_k(2, 3))
    hp%gbound_k = 1
    hp%gbound_kp => hp%gbound_k
    if (.not. associated(hp%gbound_kp, hp%gbound_k)) error stop 9
    if (associated(hp%gbound_kp, hp%gbound_k)) then
        nullify(hp%gbound_kp)
    else if (associated(hp%gbound_kp)) then
        deallocate(hp%gbound_kp)
    end if
    allocate(hp%gbound_kp(2, 3))
    if (associated(hp%gbound_kp, hp%gbound_k)) error stop 10
    deallocate(hp%gbound_kp)
    deallocate(hp%gbound_k)

    ! 5. Component-to-component contiguous pointer (allocatable target)
    allocate(ha%gbound_k(2, 3))
    ha%gbound_k = 2
    ha%gbound_kp => ha%gbound_k
    if (.not. associated(ha%gbound_kp, ha%gbound_k)) error stop 11
    if (associated(ha%gbound_kp, ha%gbound_k)) then
        nullify(ha%gbound_kp)
    else if (associated(ha%gbound_kp)) then
        deallocate(ha%gbound_kp)
    end if
    allocate(ha%gbound_kp(2, 3))
    if (associated(ha%gbound_kp, ha%gbound_k)) error stop 12
    deallocate(ha%gbound_kp)
    deallocate(ha%gbound_k)

    ! 6. Polymorphic pointer and allocatable array component targets
    cp => bt1
    if (associated(cp, h%pc)) error stop 13
    if (associated(cp, h%pal)) error stop 14
    h%pc => bt1
    cp => h%pc
    if (.not. associated(cp, h%pc)) error stop 15
    cp => bt2
    if (associated(cp, h%pc)) error stop 16
    nullify(h%pc)
    if (associated(cp, h%pc)) error stop 17

    allocate(h%pal(2))
    cp => h%pal
    if (.not. associated(cp, h%pal)) error stop 18
    cp => bt2
    if (associated(cp, h%pal)) error stop 19
    nullify(cp)

    print *, "ok"
end program
