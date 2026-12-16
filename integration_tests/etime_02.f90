! ETIME with explicit type declaration (no INTRINSIC/EXTERNAL) under
! --implicit-interface, as used in Quantum ESPRESSO PIOUD/src/pimd_subrout.f90.
subroutine scnd(t)
    implicit none
    real(8) :: t
    real(4) :: etime
    real(4), dimension(:), allocatable :: tarray
    allocate(tarray(2))
    tarray = -1.0
    t = etime(tarray)
    if (t < 0.0d0) error stop 1
    if (tarray(1) < 0.0 .or. tarray(2) < 0.0) error stop 2
    if (abs(t - dble(tarray(1) + tarray(2))) > 1.0d-5) error stop 3
    t = tarray(1)
    deallocate(tarray)
end subroutine scnd

program etime_02
    implicit none
    real(8) :: t
    t = -1.0d0
    call scnd(t)
    if (t < 0.0d0) error stop 4
    print *, "ok"
end program
