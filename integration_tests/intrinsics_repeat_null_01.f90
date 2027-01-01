program intrinsics_repeat_null_01
    use, intrinsic :: iso_fortran_env, only : i2 => int16
    implicit none

    character(len=2), parameter :: p1 = repeat(char(0), 2)
    character(len=4), parameter :: p2 = repeat(char(0) // "a", 2)
    character(len=2), parameter :: p3 = char(0) // char(0)
    character(len=4), parameter :: p4 = repeat(char(0), 2) // "  "
    integer(i2), parameter :: t1 = transfer(p1, 0_i2)

    character(len=2) :: v1
    character(len=:), allocatable :: trimmed
    integer(i2) :: val
    integer :: u

    if (len(p1) /= 2) error stop 1
    if (iachar(p1(1:1)) /= 0) error stop 2
    if (iachar(p1(2:2)) /= 0) error stop 3
    if (t1 /= 0_i2) error stop 4

    if (len(p2) /= 4) error stop 5
    if (iachar(p2(1:1)) /= 0) error stop 6
    if (p2(2:2) /= "a") error stop 7
    if (iachar(p2(3:3)) /= 0) error stop 8
    if (p2(4:4) /= "a") error stop 9

    if (iachar(p3(1:1)) /= 0) error stop 10
    if (iachar(p3(2:2)) /= 0) error stop 11

    if (len_trim(p1) /= 2) error stop 12
    if (len_trim(p4) /= 2) error stop 13
    trimmed = trim(p4)
    if (len(trimmed) /= 2) error stop 14
    if (iachar(trimmed(1:1)) /= 0) error stop 15
    if (iachar(trimmed(2:2)) /= 0) error stop 16

    v1 = repeat(char(0), 2)
    if (iachar(v1(1:1)) /= 0) error stop 17
    if (iachar(v1(2:2)) /= 0) error stop 18

    open(newunit=u, status="scratch", form="unformatted", access="stream")
    write(u, pos=1) p1
    read(u, pos=1) val
    close(u)
    if (val /= 0_i2) error stop 19

    print *, "ok"
end program intrinsics_repeat_null_01
