! Formatted READ with bounds that an earlier item of the statement defines,
! together with control edits after the last item, a comma that ends a field,
! a field that is not valid, PAD= with trailing blanks, and SIZE=.
program read_formatted_dependent_07
    implicit none
    integer :: n, a(4), i, u, ios, sz
    real :: r(4)
    character(12) :: line, s, recs(3)

    open(newunit=u, status="scratch")
    write(u, "(a)") " 2 3 4", "skipped", " 2 1,22, 3", "after comma"
    write(u, "(a)") " 2 5 x", "after error", " 2 1.5 2.5", "after colon"
    rewind(u)

    ! The slash after the last item skips a record
    a = 0
    read(u, "(3i2,/)") n, a(1:n)
    if (n /= 2 .or. any(a /= [3, 4, 0, 0])) error stop 1

    ! A comma ends a field that is read after the bounds are known
    a = 0
    read(u, "(i2,3i4)") n, (a(i), i=1,n), a(n+2)
    if (n /= 2 .or. any(a /= [1, 22, 0, 3])) error stop 2
    read(u, "(a)") line
    if (line /= "after comma") error stop 3

    ! A field that is not valid: IOSTAT= is set, the items before it are
    ! defined, and the next READ starts after the record
    a = 0
    read(u, "(3i2)", iostat=ios) n, a(1:n)
    if (ios <= 0 .or. n /= 2 .or. a(1) /= 5) error stop 4
    read(u, "(a)") line
    if (line /= "after error") error stop 5

    ! The colon ends the format when no item is left: no slash is processed
    r = 0
    read(u, "(i2,2(f4.1,:),//)") n, r(n:1:-1)
    if (any(abs(r - [2.5, 1.5, 0.0, 0.0]) > 1e-6)) error stop 6
    read(u, "(a)") line
    if (line /= "after colon") error stop 7
    close(u)

    ! PAD='NO': the record ends in a field of the section
    open(newunit=u, status="scratch")
    write(u, "(a)") " 2 3  4", "next"
    rewind(u)
    a = 0
    read(u, "(i2,i2,i5)", pad="no ", iostat=ios) n, a(1:n)
    if (.not. is_iostat_eor(ios) .or. n /= 2 .or. a(1) /= 3) error stop 8
    rewind(u)
    a = 0
    read(u, "(i2,i2,i5)", pad="yes ", iostat=ios) n, a(1:n)
    if (ios /= 0 .or. any(a /= [3, 4, 0, 0])) error stop 9
    rewind(u)

    ! SIZE= counts all fields, and the record goes on in the next READ
    a = 0
    sz = -1
    read(u, "(i2,2i1)", advance="no", size=sz, iostat=ios) n, a(1:n)
    if (ios /= 0 .or. sz /= 4 .or. any(a /= [0, 3, 0, 0])) error stop 10
    read(u, "(i3)") i
    if (i /= 4) error stop 11
    close(u)

    ! Internal files: a scalar, and an array whose slashes select records
    s = " 2 7 8"
    a = 0
    read(s, "(3i2,/)") n, a(1:n)
    if (n /= 2 .or. any(a /= [7, 8, 0, 0])) error stop 12
    a = 0
    read(s, "(3i2)", pad="no ", iostat=ios) n, a(1:n)
    if (ios /= 0 .or. any(a /= [7, 8, 0, 0])) error stop 13
    s = " 2 7 x"
    a = 0
    read(s, "(3i2,/)", iostat=ios) n, a(1:n)
    if (ios <= 0 .or. a(1) /= 7) error stop 14
    recs = [character(12) :: " 2", " 5", " 6"]
    a = 0
    read(recs, "(i2,/,(i2))") n, (a(i), i=1,n)
    if (any(a /= [5, 6, 0, 0])) error stop 15
    recs(3) = " x"
    a = 0
    read(recs, "(i2,/,(i2))", iostat=ios) n, a(1:n)
    if (ios <= 0 .or. a(1) /= 5) error stop 16
    print *, "ok"
end program
