program coarrays_64
    ! The coarray association list of a CHANGE TEAM statement: each associate
    ! name is the selector's storage with cobounds of its own, numbered by the
    ! images of the new team.
    use iso_fortran_env, only: team_type
    implicit none

    type(team_type) :: team, single
    integer :: a[*]
    integer :: arr(3)[*]
    integer, allocatable :: alc(:)[:]
    integer :: me, tn, b

    if (num_images() /= 4) error stop 1
    me = this_image()
    a = me
    arr = [me, 10*me, 100*me]
    allocate(alc(2)[*])
    alc = me
    ! Hidden inside the construct by the associate name `b`.
    b = -1

    ! Team 1 is images 1 and 3, team 2 images 2 and 4, numbered in that order.
    tn = 2 - mod(me, 2)
    form team (tn, team, new_index = (me + 1) / 2)
    sync all

    change team (team, b[*] => a, c[2:*] => arr, d[1,*] => alc)
        if (num_images() /= 2) error stop 2

        ! A local reference is a reference to the selector.
        if (b /= me) error stop 3
        b = b + 100
        if (a /= me + 100) error stop 4
        if (any(c /= [me, 10*me, 100*me])) error stop 5
        if (size(d) /= 2) error stop 6

        ! The cobounds are those of the association, not of the selector.
        if (lcobound(b, 1) /= 1) error stop 7
        if (lcobound(c, 1) /= 2) error stop 8
        if (lcobound(d, 1) /= 1 .or. ucobound(d, 1) /= 1) error stop 9
        if (lcobound(d, 2) /= 1) error stop 10

        sync all

        ! A coindex selects an image of the new team. Image 1 of team `tn` is
        ! image `tn` of the initial team, and image 2 is image `tn + 2`.
        if (b[1] /= tn + 100) error stop 11
        if (b[2] /= tn + 102) error stop 12
        if (c(2)[2] /= 10*tn) error stop 13
        if (c(3)[3] /= 100*(tn + 2)) error stop 14
        if (d(1)[1,1] /= tn) error stop 15
        if (d(2)[1,2] /= tn + 2) error stop 16

        sync all
        if (this_image() == 1) c(1)[3] = -me
        sync all
        if (this_image() == 2 .and. c(1) /= -tn) error stop 17

        ! An associate name can itself be the selector of an association.
        form team (this_image(), single, new_index = 1)
        change team (single, e[5:*] => b)
            if (num_images() /= 1) error stop 18
            if (e /= me + 100) error stop 19
            if (lcobound(e, 1) /= 5) error stop 20
            if (e[5] /= me + 100) error stop 21
            e = e + 1000
        end team
        if (b /= me + 1100) error stop 22
    end team

    if (num_images() /= 4) error stop 23
    if (b /= -1) error stop 24
    if (a /= me + 1100) error stop 25
    if (me > 2) then
        if (arr(1) /= -(me - 2)) error stop 26
    else
        if (arr(1) /= me) error stop 27
    end if

    sync all
    if (me == 1) print *, "CHANGE TEAM coarray association tests passed"
end program coarrays_64
