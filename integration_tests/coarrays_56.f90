module coarrays_56_m
contains
    function get_team() result(r)
        integer :: r
        r = 5
    end function

    ! The host (this module) has a user-defined get_team, so the
    ! INTRINSIC statement is needed to get the intrinsic one.
    subroutine check_intrinsic()
        use iso_fortran_env, only: team_type, initial_team
        intrinsic :: get_team
        type(team_type) :: s
        s = get_team(initial_team)
        sync team (s)
        s = get_team()
        sync team (s)
    end subroutine
end module

program coarrays_56
    use iso_fortran_env, only: team_type, initial_team
    use coarrays_56_m, only: check_intrinsic
    implicit none
    type(team_type) :: t
    integer(1) :: l1
    integer(2) :: l2
    integer(4) :: l4
    integer(8) :: l8

    ! `level` may be any scalar integer kind
    l1 = int(initial_team, 1)
    l2 = int(initial_team, 2)
    l4 = int(initial_team, 4)
    l8 = int(initial_team, 8)
    t = get_team(l1)
    sync team (t)
    t = get_team(l2)
    sync team (t)
    t = get_team(l4)
    sync team (t)
    t = get_team(l8)
    sync team (t)
    t = get_team(int(initial_team, 8))
    sync team (t)

    call check_intrinsic()
    call check_user_function()
contains
    ! A user-defined get_team must not clash with the intrinsic
    subroutine check_user_function()
        use iso_fortran_env
        use coarrays_56_m
        integer :: x
        x = get_team()
        if (x /= 5) error stop 1
    end subroutine
end program
