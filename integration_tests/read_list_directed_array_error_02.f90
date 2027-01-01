! Without IOSTAT= and ERR=, a malformed value for an array item of a
! list-directed READ from an internal file is a runtime error.
program read_list_directed_array_error_02
    implicit none
    character(16) :: rec
    real(8) :: a(3)
    a = 0
    rec = '1.5 x9 2.5'
    read(rec, *) a
    print *, a
end program
