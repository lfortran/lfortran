program date_and_time_03
! DATE, TIME, and ZONE are left-justified. A longer character variable is
! blank-padded; an exact-length variable holds only the standard value.
implicit none
    character(len=20) :: date
    character(len=12) :: time
    character(len=10) :: zone
    character(len=8)  :: date_exact
    character(len=10) :: time_exact
    character(len=5)  :: zone_exact

    date = repeat('#', len(date))
    time = repeat('#', len(time))
    zone = repeat('#', len(zone))
    call date_and_time(date=date, time=time, zone=zone)
    call check_date(date(1:8))
    call check_time(time(1:10))
    call check_zone(zone(1:5))
    if (len_trim(date) /= 8) error stop "long DATE len_trim"
    if (len_trim(time) /= 10) error stop "long TIME len_trim"
    if (len_trim(zone) /= 5) error stop "long ZONE len_trim"
    if (verify(date(9:), ' ') /= 0) error stop "DATE tail is not blank"
    if (verify(time(11:), ' ') /= 0) error stop "TIME tail is not blank"
    if (verify(zone(6:), ' ') /= 0) error stop "ZONE tail is not blank"

    date_exact = repeat('#', len(date_exact))
    time_exact = repeat('#', len(time_exact))
    zone_exact = repeat('#', len(zone_exact))
    call date_and_time(date=date_exact, time=time_exact, zone=zone_exact)
    call check_date(date_exact)
    call check_time(time_exact)
    call check_zone(zone_exact)
    if (len_trim(date_exact) /= 8) error stop "exact DATE len_trim"
    if (len_trim(time_exact) /= 10) error stop "exact TIME len_trim"
    if (len_trim(zone_exact) /= 5) error stop "exact ZONE len_trim"

    print *, "ok"

contains

    subroutine check_digits(s)
        character(len=*), intent(in) :: s
        integer :: i, c
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c < iachar('0') .or. c > iachar('9')) error stop "expected digits"
        end do
    end subroutine check_digits

    subroutine check_date(s)
        character(len=8), intent(in) :: s
        call check_digits(s)
    end subroutine check_date

    subroutine check_time(s)
        character(len=10), intent(in) :: s
        call check_digits(s(1:6))
        if (s(7:7) /= '.') error stop "time has no decimal point"
        call check_digits(s(8:10))
    end subroutine check_time

    subroutine check_zone(s)
        character(len=5), intent(in) :: s
        if (s(1:1) /= '+' .and. s(1:1) /= '-') error stop "zone has no sign"
        call check_digits(s(2:5))
    end subroutine check_zone

end program date_and_time_03
