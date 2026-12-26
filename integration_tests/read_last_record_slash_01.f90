! A slash after the last record of a file, which has no final newline, reaches the
! end of the file. Without IOSTAT= or END= the program stops.
program read_last_record_slash_01
    implicit none
    character(len=2) :: first, second
    integer :: u

    open(newunit=u, access="stream", form="unformatted", status="replace", &
        file="read_last_record_slash_01.txt")
    write(u) "pq"
    close(u)
    open(newunit=u, file="read_last_record_slash_01.txt", status="old")
    read(u, "(a,/,a)") first, second
    print *, "not reached: ", first, second
end program read_last_record_slash_01
