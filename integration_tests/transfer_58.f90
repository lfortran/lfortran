program transfer_58
    use, intrinsic :: iso_fortran_env, only: int64, real64
    implicit none

    type :: field_t
        real(real64), allocatable :: a(:)
        integer(int64), allocatable :: b(:)
        real(real64), pointer :: p(:) => null()
        integer(int64), pointer :: q(:) => null()
    end type field_t

    type(field_t) :: s
    type(field_t), allocatable :: sa(:), sb(:)
    real(real64), target :: src(3)
    integer(int64), target :: dst(3)
    integer(int64) :: r(2), expected(2)
    integer :: e, n_diff

    expected = [transfer(1.0_real64, 0_int64), transfer(2.0_real64, 0_int64)]

    ! 1. Allocatable array component as source with size argument
    allocate(s%a(2))
    s%a = [1.0_real64, 2.0_real64]
    r = transfer(s%a, 0_int64, 2)
    if (any(r /= expected)) error stop 1

    ! 2. Allocatable array component as target with size argument
    allocate(s%b(2))
    s%b = transfer(s%a, 0_int64, size(s%a))
    if (any(s%b /= expected)) error stop 2

    ! 3. Pointer array components as source and target with size argument
    src = [1.0_real64, 2.0_real64, -0.0_real64]
    dst = 0_int64
    s%p => src
    s%q => dst
    s%q = transfer(s%p, 0_int64, size(s%p))
    if (s%q(1) /= expected(1)) error stop 3
    if (s%q(2) /= expected(2)) error stop 4
    if (s%q(3) /= transfer(-0.0_real64, 0_int64)) error stop 5

    ! 4. Array of derived types with allocatable array component in expression
    allocate(sa(2), sb(2))
    do e = 1, 2
        allocate(sa(e)%a(2), sb(e)%a(2))
        sa(e)%a = [real(e, real64), -0.0_real64]
        sb(e)%a = [real(e, real64), -0.0_real64]
    end do
    sb(2)%a(2) = 0.0_real64
    do e = 1, size(sa)
        n_diff = count(transfer(sa(e)%a, 0_int64, size(sa(e)%a)) /= &
                       transfer(sb(e)%a, 0_int64, size(sb(e)%a)))
        if (e == 1 .and. n_diff /= 0) error stop 6
        if (e == 2 .and. n_diff /= 1) error stop 7
    end do

    print *, "ok"
end program transfer_58
