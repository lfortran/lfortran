module coarrays_57_m
    use iso_fortran_env, only: team_type
    implicit none
    type :: holder
        type(team_type) :: t
    end type
contains
    subroutine sync_on(t)
        type(team_type), intent(in) :: t
        sync team (t)
    end subroutine
end module

program coarrays_57
    use iso_fortran_env, only: team_type
    use coarrays_57_m
    implicit none
    type(team_type) :: teams(2), w
    type(team_type), allocatable :: at(:)
    type(holder) :: h

    ! array element
    teams(1) = get_team()
    sync team (teams(1))
    teams(2) = teams(1)
    sync team (teams(2))

    ! allocatable array element
    allocate(at(2))
    at(2) = get_team()
    sync team (at(2))

    ! component
    h%t = get_team()
    sync team (h%t)

    ! passed to a procedure that syncs on it
    w = get_team()
    call sync_on(w)
    call sync_on(teams(1))
    call sync_on(h%t)
end program
