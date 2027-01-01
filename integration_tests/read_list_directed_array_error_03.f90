! Without IOSTAT= and END=, the end of an internal file is a runtime error
! for an array item.
program read_list_directed_array_error_03
    implicit none
    character(16) :: rec
    integer :: a(3)
    a = 0
    rec = '1 2'
    read(rec, *) a
    print *, a
end program
