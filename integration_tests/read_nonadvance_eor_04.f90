! The last record of a file may end without a newline. A formatted READ that
! needs more characters than are left in it reaches the end of the record, and
! not the end of the file.
program read_nonadvance_eor_04
    use iso_fortran_env, only: iostat_end, iostat_eor
    implicit none
    character(len=*), parameter :: path = "read_nonadvance_eor_04.txt"
    character(len=6) :: s, t
    integer :: u, i, j, n, stat
    real :: x

    ! A loop that collects a line in pieces sees where the last line ends
    call open_text("first" // new_line("a") // "seventeen")
    read(u, "(a)", advance="no", iostat=stat, size=n) s
    if (stat /= iostat_eor .or. n /= 5 .or. s /= "first") error stop 1
    read(u, "(a)", advance="no", iostat=stat, size=n) s
    if (stat /= 0 .or. n /= 6 .or. s /= "sevent") error stop 2
    read(u, "(a)", advance="no", iostat=stat, size=n) s
    if (stat /= iostat_eor .or. n /= 3 .or. s /= "een") error stop 3
    read(u, "(a)", advance="no", iostat=stat, size=n) s
    if (stat /= iostat_end .or. n /= 0) error stop 4
    close(u, status="delete")

    ! The EOR= branch
    call open_text("xyz")
    n = -1
    read(u, "(a)", advance="no", eor=10, end=20, size=n) s
    error stop 5
20  error stop 6
10  if (n /= 3 .or. s /= "xyz") error stop 7
    close(u, status="delete")

    ! Numbers
    call open_text("42")
    read(u, "(i5)", advance="no", iostat=stat) i
    if (stat /= iostat_eor .or. i /= 42) error stop 8
    close(u, status="delete")
    call open_text("2.5")
    read(u, "(f9.0)", advance="no", iostat=stat) x
    if (stat /= iostat_eor .or. abs(x - 2.5) > 1e-6) error stop 9
    close(u, status="delete")

    ! A field that ends exactly at the end is complete
    call open_text("421")
    read(u, "(i3)", advance="no", iostat=stat) i
    if (stat /= 0 .or. i /= 421) error stop 10
    read(u, "(i3)", advance="no", iostat=stat) i
    if (stat /= iostat_end) error stop 11
    close(u, status="delete")

    ! An advancing READ pads the record with blanks
    call open_text("ghi")
    t = "??????"
    read(u, "(a4,a4)", iostat=stat) s, t
    if (stat /= 0 .or. s /= "ghi" .or. t /= "") error stop 12
    read(u, "(a4)", iostat=stat) s
    if (stat /= iostat_end) error stop 13
    rewind(u)
    t = "??????"
    read(u, "(a3,2x,a2)", iostat=stat) s, t
    if (stat /= 0 .or. s /= "ghi" .or. t /= "") error stop 19
    close(u, status="delete")
    call open_text(" 7 8")
    j = -1
    read(u, "(3i2)") i, n, j
    if (i /= 7 .or. n /= 8 .or. j /= 0) error stop 14
    close(u, status="delete")

    ! No record follows the last one
    call open_text("jk")
    read(u, "(a,/,a)", end=30) s, t
    error stop 16
30  rewind(u)
    read(u, "(a1,/,i3)", iostat=stat) s, i
    if (stat /= iostat_end) error stop 17
    close(u, status="delete")

    ! PAD='NO' does not allow a field to go past the end of the record
    call open_text("lm")
    read(u, "(a2,a2)", pad="no", iostat=stat) s, t
    if (stat /= iostat_end) error stop 18
    rewind(u)
    read(u, "(a2,a2)", pad="no", end=40) s, t
    error stop 20
40  rewind(u)
    read(u, "(2(a1,1x))", pad="no", end=50) s, t
    error stop 21
50  close(u, status="delete")

    ! In a stream file the second field reaches the end of the file
    call open_text("no")
    close(u)
    open(newunit=u, file=path, status="old", access="stream", form="formatted")
    read(u, "(a2,a2)", iostat=stat) s, t
    if (stat /= iostat_end) error stop 22
    rewind(u)
    read(u, "(a)", advance="no", iostat=stat, size=n) s
    if (stat /= iostat_eor .or. n /= 2 .or. s /= "no") error stop 23
    close(u, status="delete")

    ! An empty file has no record
    call open_text("")
    read(u, "(a)", advance="no", iostat=stat) s
    if (stat /= iostat_end) error stop 15
    close(u, status="delete")
    print *, "ok"

contains

    subroutine open_text(text)
        character(len=*), intent(in) :: text
        open(newunit=u, file=path, access="stream", form="unformatted", &
            status="replace")
        write(u) text
        close(u)
        open(newunit=u, file=path, status="old", action="read")
    end subroutine

end program read_nonadvance_eor_04
