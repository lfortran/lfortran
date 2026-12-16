program pointer_29
    implicit none

    type :: t
        real, allocatable :: a(:)
        real, allocatable :: m(:, :)
        real, pointer :: pa(:) => null()
    end type

    type(t), target :: x(2)
    type(t), allocatable, target :: xa(:)
    real, target :: buf(3)
    real, pointer :: p(:) => null()
    real, pointer :: pm(:, :) => null()

    buf = [10.0, 20.0, 30.0]

    ! 1. Initially disassociated pointer => unallocated allocatable array component
    p => x(1)%a
    if (associated(p)) error stop 1

    ! 2. Previously associated pointer => unallocated allocatable array component
    p => buf
    if (.not. associated(p)) error stop 2
    p => x(1)%a
    if (associated(p)) error stop 3

    ! 3. Allocate component, associate pointer, check values
    allocate(x(1)%a(3))
    x(1)%a = [1.0, 2.0, 3.0]
    p => x(1)%a
    if (.not. associated(p)) error stop 4
    if (size(p) /= 3) error stop 5
    if (any(abs(p - [1.0, 2.0, 3.0]) > 1e-6)) error stop 6

    ! 4. Deallocate component, re-associate pointer => must become disassociated
    deallocate(x(1)%a)
    p => x(1)%a
    if (associated(p)) error stop 7

    ! 5. Allocatable array of derived types with unallocated component
    allocate(xa(2))
    p => buf
    p => xa(2)%a
    if (associated(p)) error stop 8

    ! 6. Pointer array component of derived-type array element (null then associated)
    p => buf
    p => x(1)%pa
    if (associated(p)) error stop 9
    x(1)%pa => buf
    p => x(1)%pa
    if (.not. associated(p)) error stop 10
    if (any(abs(p - buf) > 1e-6)) error stop 11

    ! 7. 2D allocatable array component
    pm => x(2)%m
    if (associated(pm)) error stop 12
    allocate(x(2)%m(2, 2))
    x(2)%m = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    pm => x(2)%m
    if (.not. associated(pm)) error stop 13
    if (any(shape(pm) /= [2, 2])) error stop 14
    if (abs(pm(2, 1) - 2.0) > 1e-6 .or. abs(pm(1, 2) - 3.0) > 1e-6) error stop 15

    print *, "ok"
end program
