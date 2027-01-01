! A field past the end of the last record is not padded with PAD='NO'. Without
! IOSTAT= the program stops.
program read_last_record_pad_01
    implicit none
    character(len=2) :: first, second
    integer :: u

    open(newunit=u, access="stream", form="unformatted", status="replace", &
        file="read_last_record_pad_01.txt")
    write(u) "pq"
    close(u)
    open(newunit=u, file="read_last_record_pad_01.txt", status="old")
    read(u, "(a2,a2)", pad="no") first, second
    print *, "not reached: ", first, second
end program read_last_record_pad_01
