! A coindexed input item of READ and a coindexed internal file of WRITE are
! read into a temporary before the statement and written back after it.
! (These are not in an integration test: CI treats a coarray integration
! test with READ or WRITE as depending on files.)
program coarray_internal_io_01
    implicit none
    integer :: a(4)[*], s[*], n
    character(len=8) :: c[*]
    character(len=20) :: str
    n = num_images()
    a = 0
    s = 0
    c = "-"
    sync all
    str = "31 32"
    read(str, *) a(3:4)[n]
    str = "7"
    read(str, *) s[n]
    write(c[n], '(a)') "hi"
    sync all
    print *, a, s, c
end program
