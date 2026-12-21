subroutine read_char_implied(u, arr, n)
    implicit none
    integer, intent(in) :: u, n
    character(len=8), intent(inout) :: arr(n)
    integer :: i
    read(u) (arr(i), i=1,n)
end subroutine

program file_read_implied_do_char_01
    implicit none
    character(len=8) :: arr(3)
    integer :: u, i, n

    n = 3
    arr = ["alpha   ", "beta    ", "gamma   "]
    open(newunit=u, file="file_read_implied_do_char_01.bin", &
         form="unformatted", status="replace")
    write(u) (arr(i), i=1,n)
    close(u)

    arr = ""
    open(newunit=u, file="file_read_implied_do_char_01.bin", &
         form="unformatted", status="old")
    call read_char_implied(u, arr, n)
    close(u, status="delete")

    if (trim(arr(1)) /= "alpha") error stop 1
    if (trim(arr(2)) /= "beta") error stop 2
    if (trim(arr(3)) /= "gamma") error stop 3
    print *, "ok"
end program
