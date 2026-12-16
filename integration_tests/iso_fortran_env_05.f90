module iso_fortran_env_05_mod
    use, intrinsic :: iso_fortran_env, only: real_kinds
    implicit none
    integer, parameter :: nrk = size(real_kinds)
    integer, parameter :: rk_last = real_kinds(nrk)
    integer, parameter :: rk_list(nrk) = real_kinds
end module iso_fortran_env_05_mod

program iso_fortran_env_05
    ! real_kinds lists exactly the real kinds that selected_real_kind can
    ! return, which depend on the target (x87 extended precision is kind 10)
    use, intrinsic :: iso_fortran_env, only: real_kinds
    use iso_fortran_env_05_mod, only: nrk, rk_last, rk_list
    implicit none
    integer, parameter :: rk3 = real_kinds(3)
    integer, parameter :: k18 = selected_real_kind(18)
    integer, parameter :: r_values(8) = [1, 10, 37, 100, 307, 400, 1000, 4931]
    real(rk3) :: zero3(2) = 0.0_rk3
    logical :: found(size(real_kinds))
    integer :: i, p, k

    print *, real_kinds
    if (size(real_kinds) < 3) error stop
    if (nrk /= size(real_kinds)) error stop
    if (rk_last /= real_kinds(size(real_kinds))) error stop
    if (any(rk_list /= real_kinds)) error stop
    do i = 1, size(real_kinds)
        if (real_kinds(i) <= 0) error stop
        if (i > 1) then
            if (real_kinds(i) <= real_kinds(i - 1)) error stop
        end if
    end do

    ! Every kind selected_real_kind returns is listed, and every listed kind
    ! is returned for some precision
    if (k18 > 0) then
        if (.not. any(real_kinds == k18)) error stop
    end if
    found = .false.
    do p = 1, 40
        k = selected_real_kind(p)
        if (k < 0) cycle
        if (.not. any(real_kinds == k)) error stop
        found = found .or. real_kinds == k
    end do
    if (.not. all(found)) error stop
    do i = 1, size(r_values)
        k = selected_real_kind(r=r_values(i))
        if (k < 0) cycle
        if (.not. any(real_kinds == k)) error stop
    end do

    ! The precision increases with the position in real_kinds
    if (precision(real(0, real_kinds(1))) >= precision(real(0, real_kinds(2)))) error stop
    if (precision(real(0, real_kinds(2))) >= precision(real(0, real_kinds(3)))) error stop
    if (selected_real_kind(precision(real(0, rk3))) /= rk3) error stop

    ! An array of the third real kind
    if (kind(zero3) /= rk3) error stop
    if (precision(zero3) /= precision(real(0, rk3))) error stop
    if (any(zero3 /= 0.0_rk3)) error stop
    print *, precision(zero3), zero3
end program iso_fortran_env_05
