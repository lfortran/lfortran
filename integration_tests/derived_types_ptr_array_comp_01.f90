program derived_types_ptr_array_comp_01
    implicit none

    type :: sub_type
        integer :: val
    end type

    type :: field_type
        real :: inv
        integer :: qc
        type(sub_type) :: sub
        integer :: arr(2)
    end type

    type :: bogus_ptr_type
        type(field_type), pointer :: u(:) => null()
    end type

    type :: iv_ptr_type
        type(bogus_ptr_type), pointer :: bogus(:) => null()
    end type

    type :: bogus_alloc_type
        type(field_type), allocatable :: u(:)
    end type

    type :: iv_alloc_type
        type(bogus_alloc_type), allocatable :: bogus(:)
    end type

    type(iv_ptr_type) :: iv
    type(iv_alloc_type) :: iv_a
    type(field_type), target :: targ(3)
    type(field_type), pointer :: p(:) => null()
    real :: r(3)
    integer :: q(3), s(3), a2(3)

    ! Pointer array component inside a pointer array element
    allocate(iv%bogus(2))
    allocate(iv%bogus(1)%u(3))
    if (.not. associated(iv%bogus(1)%u)) error stop 1

    ! Scalar broadcast assignment
    iv%bogus(1)%u%inv = 42.0
    iv%bogus(1)%u%qc = 7
    iv%bogus(1)%u%sub%val = 11
    iv%bogus(1)%u%arr(2) = 99
    if (any(abs(iv%bogus(1)%u%inv - 42.0) > 1e-6)) error stop 2
    if (any(iv%bogus(1)%u%qc /= 7)) error stop 3
    if (any(iv%bogus(1)%u%sub%val /= 11)) error stop 4
    if (any(iv%bogus(1)%u%arr(2) /= 99)) error stop 5

    ! Array assignment and RHS reads
    iv%bogus(1)%u%inv = [1.5, 2.5, 3.5]
    iv%bogus(1)%u%qc = [10, 20, 30]
    iv%bogus(1)%u%sub%val = [100, 200, 300]
    iv%bogus(1)%u%arr(2) = [5, 6, 7]
    r = iv%bogus(1)%u%inv
    q = iv%bogus(1)%u%qc
    s = iv%bogus(1)%u%sub%val
    a2 = iv%bogus(1)%u%arr(2)
    if (any(abs(r - [1.5, 2.5, 3.5]) > 1e-6)) error stop 6
    if (any(q /= [10, 20, 30])) error stop 7
    if (any(s /= [100, 200, 300])) error stop 8
    if (any(a2 /= [5, 6, 7])) error stop 9

    ! Array section and scalar element of pointer array component
    if (any(abs(iv%bogus(1)%u(1:2)%inv - [1.5, 2.5]) > 1e-6)) error stop 10
    if (abs(iv%bogus(1)%u(2)%inv - 2.5) > 1e-6) error stop 11

    ! Pointer association to target array still works on whole component
    targ%inv = [9.0, 8.0, 7.0]
    iv%bogus(2)%u => targ
    if (.not. associated(iv%bogus(2)%u)) error stop 12
    if (any(abs(iv%bogus(2)%u%inv - [9.0, 8.0, 7.0]) > 1e-6)) error stop 13

    ! Standalone pointer array variable
    p => targ
    if (any(abs(p%inv - [9.0, 8.0, 7.0]) > 1e-6)) error stop 14

    deallocate(iv%bogus(1)%u)
    deallocate(iv%bogus)

    ! Allocatable array component inside an allocatable array element
    allocate(iv_a%bogus(1))
    allocate(iv_a%bogus(1)%u(3))
    iv_a%bogus(1)%u%inv = 55.0
    iv_a%bogus(1)%u%qc = 13
    iv_a%bogus(1)%u%sub%val = 21
    if (any(abs(iv_a%bogus(1)%u%inv - 55.0) > 1e-6)) error stop 15
    if (any(iv_a%bogus(1)%u%qc /= 13)) error stop 16
    if (any(iv_a%bogus(1)%u%sub%val /= 21)) error stop 17

    iv_a%bogus(1)%u%inv = [4.0, 5.0, 6.0]
    r = iv_a%bogus(1)%u%inv
    if (any(abs(r - [4.0, 5.0, 6.0]) > 1e-6)) error stop 18

    print *, "ok"
end program
