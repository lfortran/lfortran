program do_concurrent_48
! A scalar one iteration of a parallel loop defines keeps the value of that
! iteration when the only statements after the loop that read it do not
! name it: they read it through the associate name of an ASSOCIATE
! construct around the loop (directly, or through the name an inner
! construct gives to that name), or a namelist output statement reads it
! as a variable of the group.
implicit none
integer, parameter :: n = 4096
integer :: x1, x3, m, i, b(n), u, ios, nbad
real(8) :: x2, t
character(len=80) :: line
character(len=80) :: compact
logical :: found
namelist /g/ m

x1 = -1
associate (p => x1)
    do concurrent (i = 1:n)
        if (i == 5) x1 = 50
        b(i) = i
    end do
    if (p /= 50) error stop 1
end associate
call check(1)

x2 = -1
t = -1
associate (p2 => x2, q2 => t)
    do concurrent (i = 1:n)
        t = real(i, 8)
        b(i) = 2*int(t)
        if (i == 5) x2 = t
    end do
    if (p2 /= 5) error stop 2
end associate
call check(2)

x3 = -1
associate (p => x3)
    associate (q => p)
        do concurrent (i = 1:n)
            if (i == 9) x3 = 70
            b(i) = i
        end do
        if (q /= 70) error stop 3
    end associate
end associate
call check(1)

m = -1
do concurrent (i = 1:n)
    if (i == 11) m = 80
    b(i) = i
end do
call check(1)
open(newunit=u, status="scratch", action="readwrite")
write(u, nml=g)
rewind(u)
found = .false.
do
    read(u, "(a)", iostat=ios) line
    if (ios /= 0) exit
    compact = upper_no_blanks(line)
    if (index(compact, "M=80") > 0) found = .true.
end do
close(u)
if (.not. found) error stop 4
print *, "ok"

contains

subroutine check(f)
integer, intent(in) :: f
integer :: j
nbad = 0
do j = 1, n
    if (b(j) /= f*j) nbad = nbad + 1
end do
if (nbad /= 0) error stop 5
end subroutine

function upper_no_blanks(s) result(r)
character(len=*), intent(in) :: s
character(len=80) :: r
integer :: j, k, c
r = " "
k = 0
do j = 1, len_trim(s)
    if (s(j:j) == " ") cycle
    k = k + 1
    c = iachar(s(j:j))
    if (c >= iachar("a") .and. c <= iachar("z")) c = c - 32
    r(k:k) = achar(c)
end do
end function

end program
