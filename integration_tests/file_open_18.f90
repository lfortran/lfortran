program file_open_18
    ! Verify unformatted files are opened in binary mode (no LF -> CRLF or
    ! Ctrl-Z EOF translation on Windows) for both explicit FORM='UNFORMATTED'
    ! and default FORM with ACCESS='STREAM', as well as ACCESS='SEQUENTIAL'.
    use iso_fortran_env, only: int8, int32, int64
    implicit none

    integer :: u, ios
    integer(int32) :: x_out, x_in, y_out, y_in
    integer(int64) :: fsize
    integer(int8) :: bytes_out(6), bytes_in(6)
    character(len=*), parameter :: f_stream_explicit = 'file_open_18_stream_exp.bin'
    character(len=*), parameter :: f_stream_default  = 'file_open_18_stream_def.bin'
    character(len=*), parameter :: f_stream_unknown  = 'file_open_18_stream_unk.bin'
    character(len=*), parameter :: f_seq_unformatted = 'file_open_18_seq_unf.bin'

    x_out = 10_int32  ! contains byte 0x0A (LF)
    y_out = 26_int32  ! contains byte 0x1A (Ctrl-Z, text-mode EOF on Windows)
    bytes_out = [10_int8, 13_int8, 10_int8, 26_int8, 0_int8, 10_int8]

    ! 1. ACCESS='STREAM' with explicit FORM='UNFORMATTED'
    open(newunit=u, file=f_stream_explicit, access='stream', form='unformatted', &
         status='replace', action='write', iostat=ios)
    if (ios /= 0) error stop 1
    write(u) x_out
    close(u)

    inquire(file=f_stream_explicit, size=fsize)
    if (fsize /= 4_int64) error stop 2

    open(newunit=u, file=f_stream_explicit, access='stream', form='unformatted', &
         status='old', action='read', iostat=ios)
    if (ios /= 0) error stop 3
    read(u) x_in
    close(u, status='delete')
    if (x_in /= x_out) error stop 4

    ! 2. ACCESS='STREAM' with default FORM (omitted) and special bytes
    open(newunit=u, file=f_stream_default, access='stream', &
         status='replace', action='write', iostat=ios)
    if (ios /= 0) error stop 5
    write(u) bytes_out
    close(u)

    inquire(file=f_stream_default, size=fsize)
    if (fsize /= 6_int64) error stop 6

    open(newunit=u, file=f_stream_default, access='stream', &
         status='old', action='read', iostat=ios)
    if (ios /= 0) error stop 7
    read(u) bytes_in
    close(u, status='delete')
    if (any(bytes_in /= bytes_out)) error stop 8

    ! 3. ACCESS='STREAM' with STATUS='UNKNOWN' (creates new file)
    open(newunit=u, file=f_stream_unknown, access='stream', form='unformatted', &
         status='unknown', iostat=ios)
    if (ios /= 0) error stop 9
    write(u) x_out
    close(u)

    inquire(file=f_stream_unknown, size=fsize)
    if (fsize /= 4_int64) error stop 10

    open(newunit=u, file=f_stream_unknown, access='stream', form='unformatted', &
         status='old', action='read', iostat=ios)
    if (ios /= 0) error stop 11
    read(u) x_in
    close(u, status='delete')
    if (x_in /= x_out) error stop 12

    ! 4. ACCESS='SEQUENTIAL' with FORM='UNFORMATTED'
    open(newunit=u, file=f_seq_unformatted, access='sequential', form='unformatted', &
         status='replace', action='write', iostat=ios)
    if (ios /= 0) error stop 13
    write(u) x_out, y_out
    close(u)

    open(newunit=u, file=f_seq_unformatted, access='sequential', form='unformatted', &
         status='old', action='read', iostat=ios)
    if (ios /= 0) error stop 14
    read(u) x_in, y_in
    close(u, status='delete')
    if (x_in /= x_out .or. y_in /= y_out) error stop 15

    print *, 'ok'
end program file_open_18
