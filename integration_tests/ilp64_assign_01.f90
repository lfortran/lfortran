! ASSIGN and assigned GO TO with 8-byte default integers
program ilp64_assign_01
    implicit none
    integer :: label, before, after, n
    common /block/ before, label, after

    before = 1
    after = 3
    n = 0
    assign 10 to label
    go to label
    error stop
10  n = n + 1
    if (n == 2) go to 30
    assign 20 to label
    go to label (10, 20)
    error stop
20  assign 10 to label
    go to label
    error stop
30  if (kind(label) /= 8) error stop
    if (before /= 1 .or. after /= 3) error stop
    call check_common()
    print *, n
end program

subroutine check_common()
    implicit none
    integer(8) :: before, label, after
    common /block/ before, label, after
    if (before /= 1 .or. after /= 3) error stop
end subroutine
