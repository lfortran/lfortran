module entry_access_01_mod
    ! PUBLIC and PRIVATE statements with the names of ENTRY points
    implicit none
    private
    public :: warm, chill, degrees, boiling, frozen
    real :: temp = 20.0
contains
    subroutine warm(d)
        real, intent(in) :: d
        temp = temp + d
        return
        entry chill(d)
        temp = temp - d
    end subroutine warm

    real function degrees()
        logical :: boiling, frozen
        degrees = temp
        return
        entry boiling()
        boiling = temp >= 100.0
        return
        entry frozen()
        frozen = temp <= 0.0
    end function degrees
end module entry_access_01_mod

module entry_access_01_open
    implicit none
    private :: hidden
    integer :: calls = 0
contains
    subroutine count_one()
        calls = calls + 1
        return
        entry hidden()
        calls = calls + 100
    end subroutine count_one

    subroutine count_hidden()
        call hidden()
    end subroutine count_hidden
end module entry_access_01_open

program entry_access_01
    use entry_access_01_mod
    use entry_access_01_open
    implicit none
    call warm(85.0)
    if (abs(degrees() - 105.0) > 1e-4) error stop 1
    if (.not. boiling()) error stop 2
    call chill(5.0)
    call cool_renamed(110.0)
    if (abs(degrees() + 10.0) > 1e-4) error stop 3
    if (.not. frozen()) error stop 4
    if (boiling()) error stop 5
    call count_one()
    call count_hidden()
    call hidden()
    if (calls /= 1101) error stop 6
    print *, degrees(), calls
contains
    subroutine cool_renamed(d)
        use entry_access_01_mod, only: cool_down => chill
        real, intent(in) :: d
        call cool_down(d)
    end subroutine cool_renamed

    ! The entry point of this name is private
    subroutine hidden()
        calls = calls + 1000
    end subroutine hidden
end program entry_access_01
