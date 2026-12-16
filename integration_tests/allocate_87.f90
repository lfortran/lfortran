module allocate_87_mod
    implicit none
contains
    logical function coalesce(ncontrols, rows) result(ready)
        integer, intent(in) :: ncontrols
        integer, intent(out) :: rows(:)
        integer, allocatable :: slots(:), terms(:)
        real(8), allocatable :: sums(:), magnitudes(:)
        integer :: status

        ready = .false.
        allocate(slots(ncontrols), stat=status)
        if (status /= 0) return
        allocate(terms(ncontrols), stat=status)
        if (status /= 0) return
        allocate(sums(ncontrols), stat=status)
        if (status /= 0) return
        allocate(magnitudes(ncontrols), stat=status)
        if (status /= 0) return
        slots = 0
        terms = 1
        sums = 2.0d0
        magnitudes = 3.0d0
        rows(1) = slots(1) + terms(1) + int(sums(1) + magnitudes(1))
        ready = .true.
    end function

    subroutine check_nonzero_initial_stat(n, ok)
        integer, intent(in) :: n
        logical, intent(out) :: ok
        integer, allocatable :: buf(:)
        integer :: status

        status = 42
        allocate(buf(n), stat=status)
        if (status /= 0) then
            ok = .false.
            return
        end if
        buf = 7
        ok = (buf(1) == 7 .and. buf(n) == 7)
    end subroutine

    subroutine caller(n, rows, ok)
        integer, intent(in) :: n
        integer, intent(out) :: rows(:)
        logical, intent(out) :: ok
        ok = coalesce(n, rows)
    end subroutine
end module

program allocate_87
    use allocate_87_mod
    implicit none
    integer :: rows(4)
    logical :: ok

    call caller(4, rows, ok)
    if (.not. ok .or. rows(1) /= 6) error stop

    call check_nonzero_initial_stat(4, ok)
    if (.not. ok) error stop
end program
