! HOSTNM GNU extension intrinsic function and subroutine.
program hostnm_01
    use iso_fortran_env, only: int64
    implicit none
    character(len=256) :: h1, h2, h3, h4, h5
    character(len=2) :: h_short
    integer :: st
    integer(int64) :: st64

    h1 = ""
    st = hostnm(h1)
    if (st /= 0) error stop 1
    if (len_trim(h1) == 0) error stop 2

    h2 = ""
    st = hostnm(c=h2)
    if (st /= 0) error stop 3
    if (trim(h2) /= trim(h1)) error stop 4

    h3 = ""
    st64 = -1_int64
    call hostnm(h3, st64)
    if (st64 /= 0_int64) error stop 5
    if (trim(h3) /= trim(h1)) error stop 6

    h4 = ""
    call hostnm(h4)
    if (trim(h4) /= trim(h1)) error stop 7

    h5 = ""
    st = -1
    call hostnm(h5, status=st)
    if (st /= 0) error stop 8
    if (trim(h5) /= trim(h1)) error stop 9

    h_short = ""
    st = hostnm(h_short)
    if (st == 0) then
        if (h_short /= h1(1:2)) error stop 10
    end if

    print *, "ok"
end program hostnm_01
