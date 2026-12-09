module coarrays_57_m
    use iso_fortran_env, only: team_type
    implicit none
    type :: holder
        type(team_type) :: t
    end type
    type(team_type) :: t
contains
    subroutine sync_on(t)
        type(team_type), intent(in) :: t
        sync team (t)
    end subroutine

    function my_team() result(r)
        type(team_type) :: r
        r = t
    end function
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

    ! pass through a wrapper procedure
    call pass_thru(w)
    call pass_array(teams)
    call pass_holder(h)

    ! function return
    form team (mod(this_image() - 1, 2) + 1, t)
    change team (my_team())
        sync team (my_team())
    end team
contains
    subroutine pass_thru(t)
        type(team_type), intent(in) :: t
        call sync_on(t)
    end subroutine

    subroutine pass_array(teams)
        type(team_type), intent(in) :: teams(:)
        call sync_on(teams(1))
    end subroutine

    subroutine pass_holder(h)
        type(holder), intent(in) :: h
        call sync_on(h%t)
    end subroutine
end program
