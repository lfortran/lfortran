! notify_type and NOTIFY WAIT: the variable is a coarray, an element of one,
! or a component of an element of a derived type coarray.
program coarray_notify_01
    use iso_fortran_env, only: notify_type
    implicit none
    type :: my_type
        type(notify_type) :: nots(4)
    end type
    type(notify_type) :: n[*]
    type(notify_type) :: ns(3)[*]
    type(my_type) :: foo(2)[*]
    integer :: stat
    integer(8) :: count8
    character(len=64) :: msg

    stat = 0
    count8 = 2
    msg = ""
    notify wait(n)
    notify wait(ns(2))
    notify wait(foo(2)%nots(3))
    notify wait(n, until_count=2)
    notify wait(n, until_count=count8, stat=stat)
    notify wait(ns(3), stat=stat, errmsg=msg, until_count=1)
    notify wait(foo(1)%nots(1), until_count=count8, stat=stat, errmsg=msg)
end program
