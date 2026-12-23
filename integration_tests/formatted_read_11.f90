program formatted_read_11
! Formatted READs from standard input whose format has control edit
! descriptors after the last item. The program runs itself as a child with
! prepared input.
implicit none
character(1024) :: executable
character(3) :: a
integer :: u, i, n, ios
if (command_argument_count() > 0) then
    read(*, '(//)')
    read '(a3)', a
    if (a /= "r04") error stop 1
    read(*, '(a3,/)') a
    if (a /= "r05") error stop 2
    read(5, '(/)')
    read(5, '(1x,i2)') n
    if (n /= 9) error stop 3
    read(5, '(a3,/)', iostat=ios) a
    if (a /= "r10" .or. .not. is_iostat_end(ios)) error stop 4
else
    call get_command_argument(0, executable)
    open(newunit=u, file="formatted_read_11_in.txt", status="replace")
    do i = 1, 10
        write(u, '(a,i2.2)') "r", i
    end do
    close(u)
    call execute_command_line('"' // trim(executable) // &
        '" child < formatted_read_11_in.txt', exitstat=ios)
    if (ios /= 0) error stop 5
    open(newunit=u, file="formatted_read_11_in.txt", status="old")
    close(u, status="delete")
end if
end program
