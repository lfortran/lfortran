program read_147
    ! PAD= in a READ statement is compared without regard to trailing blanks
    ! and to case. With PAD='NO' a short record is an end of record.
    implicit none
    character(len=5) :: p, c
    integer :: u, ios

    open(newunit=u, status='scratch', form='formatted')
    write(u, '(a)') 'ab', 'cd'

    rewind(u)
    read(u, '(a4)', pad='no', iostat=ios) c
    if (ios == 0) error stop 1
    rewind(u)
    read(u, '(a4)', pad='no ', iostat=ios) c
    if (ios == 0) error stop 2
    p = 'NO'
    rewind(u)
    read(u, '(a4)', pad=p, iostat=ios) c
    if (ios == 0) error stop 3

    ! A record that is long enough
    rewind(u)
    read(u, '(a2)', pad=p, iostat=ios) c
    if (ios /= 0 .or. c /= 'ab') error stop 4

    rewind(u)
    read(u, '(a4)', pad='yes  ', iostat=ios) c
    if (ios /= 0 .or. c /= 'ab') error stop 5
    p = 'Yes'
    rewind(u)
    read(u, '(a4)', pad=p, iostat=ios) c
    if (ios /= 0 .or. c /= 'ab') error stop 6
    close(u)

    print *, 'ok'
end program read_147
