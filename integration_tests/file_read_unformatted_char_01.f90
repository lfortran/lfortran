program file_read_unformatted_char_01
    use iso_fortran_env, only: int64
    implicit none
    character(len=20) :: title
    integer(int64) :: n1, n2, arr(4)
    integer :: u

    title = "header title"
    n1 = 1_int64
    n2 = 42_int64
    arr = [10_int64, 20_int64, 30_int64, 40_int64]

    open(newunit=u, file="file_read_unformatted_char_01.bin", &
         form="unformatted", status="replace")
    write(u) title, n1, n2, arr
    close(u)

    title = ""
    n1 = 0_int64
    n2 = 0_int64
    arr = 0_int64

    open(newunit=u, file="file_read_unformatted_char_01.bin", &
         form="unformatted", status="old")
    read(u) title, n1, n2, arr
    close(u, status="delete")

    if (trim(title) /= "header title") error stop 1
    if (n1 /= 1_int64) error stop 2
    if (n2 /= 42_int64) error stop 3
    if (any(arr /= [10_int64, 20_int64, 30_int64, 40_int64])) error stop 4
    print *, "ok"
end program
