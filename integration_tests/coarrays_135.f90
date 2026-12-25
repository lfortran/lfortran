! notify_type and NOTIFY WAIT. Nothing notifies the variables yet (that needs
! the NOTIFY= specifier), so the NOTIFY WAIT statements are only compiled.
program coarrays_135
    use iso_fortran_env, only: notify_type
    implicit none
    type(notify_type) :: n[*]
    type(notify_type) :: ns(3)[*]
    integer :: stat
    integer(8) :: count8
    character(len=64) :: msg

    stat = 0
    count8 = 2
    msg = ""
    if (num_images() < 0) then
        notify wait(n)
        notify wait(ns(2))
        notify wait(n, until_count=2)
        notify wait(n, until_count=count8, stat=stat)
        notify wait(ns(3), stat=stat, errmsg=msg, until_count=1)
    end if

    sync all
    if (this_image() == 1) print *, "ok"
end program
