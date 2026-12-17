program do_concurrent_35
! Loops inside an IF and a DO of the host, inside a BLOCK whose variables
! are the temporaries, inside an ASSOCIATE, and in a contained procedure
! whose temporaries are variables of the host.
implicit none
integer, parameter :: n = 100000
real(8) :: b(n), t
integer :: i, k, rep, found2

do rep = 1, 2
    if (rep > 0) then
        do concurrent (i = 1:n)
            t = real(i + rep, 8)
            do k = 1, 20
                t = t + 1
            end do
            b(i) = t
        end do
        do i = 1, n
            if (abs(b(i) - (real(i + rep, 8) + 20)) > 1d-9) error stop
        end do
    end if
end do

block
    real(8) :: u, w(4)
    integer :: j, found
    found = -1
    do concurrent (i = 1:n)
        u = real(i, 8)
        do j = 1, 4
            w(j) = u + j
        end do
        do j = 1, 20
            u = u + 1
        end do
        b(i) = u + sum(w)
        if (i == 99) found = i
    end do
    do i = 1, n
        if (abs(b(i) - (5*real(i, 8) + 30)) > 1d-9) error stop
    end do
    if (found /= 99) error stop
end block

found2 = -1
associate (bb => b)
    do concurrent (i = 1:n)
        t = real(i, 8)
        do k = 1, 20
            t = t + 1
        end do
        bb(i) = t
        if (i == 7) found2 = 3*i
    end do
end associate
do i = 1, n
    if (abs(b(i) - (real(i, 8) + 20)) > 1d-9) error stop
end do
if (found2 /= 21) error stop

found2 = -1
call host_temporaries()
do i = 1, n
    if (abs(b(i) - (real(i, 8) + 30)) > 1d-9) error stop
end do
if (found2 /= 11) error stop
print *, "ok"

contains

subroutine host_temporaries()
    integer :: j
    do concurrent (j = 1:n)
        t = real(j, 8)
        do k = 1, 30
            t = t + 1
        end do
        b(j) = t
        if (j == 11) found2 = j
    end do
end subroutine

end program
