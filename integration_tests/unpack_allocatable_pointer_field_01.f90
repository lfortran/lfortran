program unpack_allocatable_pointer_field_01
    ! Test unpack with allocatable and pointer FIELD arrays (and scalars),
    ! combined with fixed-size, allocatable, and pointer MASK and VECTOR
    ! arguments (#14450).
    implicit none

    integer, allocatable :: ia(:), iv(:), ires(:)
    integer :: ifixed(3)
    logical, allocatable :: amask(:), amask2(:, :)
    integer, allocatable :: ia2(:, :), ires2(:, :)

    real, pointer :: pf(:), pv(:)
    real, allocatable :: rres(:)
    real :: rv(2), rfixed(2)
    logical, pointer :: pmask(:)

    integer, allocatable :: iscalar
    real, pointer :: rscalar
    character(len=:), allocatable :: cscalar
    character(len=:), pointer :: pcscalar
    character(len=2), target :: ctarget
    character(len=2) :: cv(2), cres(3)

    ! 1. Allocatable array FIELD with fixed-size MASK (#14450)
    allocate(ia(3), iv(2), ires(3))
    ia = [10, 20, 30]
    iv = [1, 2]
    if (any(unpack(iv, [.true., .false., .true.], ia) /= [1, 20, 2])) error stop 1
    ifixed = unpack([1, 2], [.true., .false., .true.], ia)
    if (any(ifixed /= [1, 20, 2])) error stop 2
    ires(:) = unpack(iv, [.false., .true., .true.], ia)
    if (any(ires /= [10, 1, 2])) error stop 3

    ! 2. Allocatable array FIELD with allocatable MASK (1D and 2D)
    allocate(amask(3))
    amask = [.false., .true., .false.]
    ires = unpack(iv, amask, ia)
    if (any(ires /= [10, 1, 30])) error stop 4

    allocate(ia2(2, 2), amask2(2, 2), ires2(2, 2))
    ia2 = reshape([10, 20, 30, 40], [2, 2])
    amask2 = reshape([.true., .false., .false., .true.], [2, 2])
    ires2 = unpack(iv, amask2, ia2)
    if (any(ires2(:, 1) /= [1, 20])) error stop 5
    if (any(ires2(:, 2) /= [30, 2])) error stop 6

    ! 3. Pointer array FIELD with pointer MASK (CP2K pattern)
    allocate(pf(2), pv(2), pmask(2), rres(2))
    rv = [1.0, 2.0]
    pv = [3.0, 4.0]
    pmask = [.true., .true.]
    pf = [0.0, 0.0]
    rres(:) = unpack(rv, mask=pmask, field=pf)
    if (any(abs(rres - [1.0, 2.0]) > 1e-6)) error stop 7
    pmask = [.false., .true.]
    pf = [-1.0, -2.0]
    rres = unpack(pv, mask=pmask, field=pf)
    if (any(abs(rres - [-1.0, 3.0]) > 1e-6)) error stop 8

    ! 4. Pointer array FIELD with fixed-size MASK
    rfixed = unpack(rv, [.true., .false.], pf)
    if (any(abs(rfixed - [1.0, -2.0]) > 1e-6)) error stop 9

    ! 5. Mixed pointer/allocatable FIELD and MASK
    deallocate(amask)
    allocate(amask(2))
    amask = [.true., .false.]
    rres = unpack(rv, amask, pf)
    if (any(abs(rres - [1.0, -2.0]) > 1e-6)) error stop 10

    deallocate(ia, ires)
    allocate(ia(2), ires(2))
    ia = [7, 8]
    ires = unpack(iv, pmask, ia)
    if (any(ires /= [7, 1])) error stop 11

    ! 6. Allocatable and pointer scalar FIELD
    allocate(iscalar, rscalar)
    iscalar = 99
    rscalar = -5.0
    if (any(unpack(iv, [.true., .false., .true.], iscalar) /= [1, 99, 2])) error stop 12
    rres = unpack(rv, pmask, rscalar)
    if (any(abs(rres - [-5.0, 1.0]) > 1e-6)) error stop 13

    ! 7. Deferred-length allocatable and pointer character scalar FIELD
    cv = ["ab", "cd"]
    cscalar = "xx"
    cres = unpack(cv, [.true., .false., .true.], cscalar)
    if (cres(1) /= "ab" .or. cres(2) /= "xx" .or. cres(3) /= "cd") error stop 14

    ctarget = "yy"
    pcscalar => ctarget
    cres = unpack(cv, [.false., .true., .true.], pcscalar)
    if (cres(1) /= "yy" .or. cres(2) /= "ab" .or. cres(3) /= "cd") error stop 15

    ! 8. Non-constant expression-length character scalar FIELD
    call test_exprlen_char_scalar(2)

    deallocate(pf, pv, pmask, rscalar, cscalar)
    print *, "OK"
contains
    subroutine test_exprlen_char_scalar(n)
        integer, intent(in) :: n
        character(len=n) :: cfield
        character(len=n) :: cvec(2), cout(3)
        cfield = "zz"
        cvec = ["ab", "cd"]
        cout = unpack(cvec, [.true., .false., .true.], cfield)
        if (cout(1) /= "ab" .or. cout(2) /= "zz" .or. cout(3) /= "cd") error stop 16
    end subroutine
end program
