! Without IOSTAT= and END=, the end of an internal file is a runtime error
! for a character item.
program read_list_directed_string_end_02
    implicit none
    character(8) :: rec
    character(4) :: c1, c2
    rec = 'a'
    read(rec, *) c1, c2
    print *, c1, c2
end program
