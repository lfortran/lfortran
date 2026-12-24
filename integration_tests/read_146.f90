program read_146
    ! With PAD='NO' a field after the end of an internal file is an end of
    ! record, which stops the program without IOSTAT= and EOR=. GFortran pads.
    implicit none
    character(len=2) :: s = 'ab', a, b

    read(s, '(a2)', pad='no') a
    if (a /= 'ab') stop
    read(s, '(a2,a2)', pad='no') a, b
    print *, 'not reached'
end program read_146
