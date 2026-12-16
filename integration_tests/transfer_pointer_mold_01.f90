! `transfer` with pointer and allocatable `mold` (scalar and array, with and
! without `size`) (#20783).
program transfer_pointer_mold_01
    implicit none
    integer(4), parameter :: bits_one = 1065353216_4
    integer(4), parameter :: bits_two = 1073741824_4
    integer(4) :: iv, ires
    integer(4), allocatable :: isrc(:)
    real(4), target :: tgt, tgt_arr(2)
    real(4), pointer :: p, p_unassoc, pa(:)
    integer(4), pointer :: ip
    real(4), allocatable :: a, aa(:)
    real(4) :: r, rarr(2)

    tgt = 0.0_4
    p => tgt
    nullify(p_unassoc)
    nullify(ip)
    tgt_arr = 0.0_4
    pa => tgt_arr

    ! 1. Scalar pointer MOLD (constant and runtime source, associated and unassociated)
    r = transfer(bits_one, p)
    if (r /= 1.0_4) error stop 1

    iv = bits_two
    r = transfer(iv, p)
    if (r /= 2.0_4) error stop 2

    r = transfer(bits_one, p_unassoc)
    if (r /= 1.0_4) error stop 3

    ires = transfer(1.0_4, ip)
    if (ires /= bits_one) error stop 4

    ! 2. Scalar pointer MOLD used directly in an expression
    if (transfer(bits_one, p) + 1.0_4 /= 2.0_4) error stop 5

    ! 3. Scalar pointer MOLD with SIZE
    rarr = transfer([bits_one, bits_two], p, 2)
    if (rarr(1) /= 1.0_4 .or. rarr(2) /= 2.0_4) error stop 6

    ! 4. Array pointer MOLD without SIZE (compile-time and runtime source size)
    rarr = 0.0_4
    rarr = transfer([bits_one, bits_two], pa)
    if (rarr(1) /= 1.0_4 .or. rarr(2) /= 2.0_4) error stop 7
    if (size(transfer([bits_one, bits_two], pa)) /= 2) error stop 8

    allocate(isrc(2))
    isrc = [bits_one, bits_two]
    rarr = 0.0_4
    rarr = transfer(isrc, pa)
    if (rarr(1) /= 1.0_4 .or. rarr(2) /= 2.0_4) error stop 9
    if (size(transfer(isrc, pa)) /= 2) error stop 10

    ! 5. Array pointer MOLD with SIZE
    rarr = 0.0_4
    rarr = transfer(isrc, pa, 2)
    if (rarr(1) /= 1.0_4 .or. rarr(2) /= 2.0_4) error stop 11

    ! 6. Scalar and array allocatable MOLD (with and without SIZE)
    r = transfer(bits_one, a)
    if (r /= 1.0_4) error stop 12

    rarr = 0.0_4
    rarr = transfer([bits_one, bits_two], a, 2)
    if (rarr(1) /= 1.0_4 .or. rarr(2) /= 2.0_4) error stop 13

    rarr = 0.0_4
    rarr = transfer(isrc, aa)
    if (rarr(1) /= 1.0_4 .or. rarr(2) /= 2.0_4) error stop 14
    if (size(transfer(isrc, aa)) /= 2) error stop 15

    deallocate(isrc)
    print *, "ok"
end program transfer_pointer_mold_01
