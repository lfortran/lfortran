program flush_06
! CALL FLUSH ignores a unit that is not connected, as in GFortran; the FLUSH
! statement reports an error
implicit none
integer :: ios, i
integer(8) :: u8
character(len=5) :: line

call flush(47)
u8 = 48
call flush(u8)
do i = 1, 3
    if (i == 2) call flush(40 + i)
end do
!$omp parallel
call flush(47)
!$omp end parallel
flush(47, iostat=ios)
if (ios == 0) error stop 1

! a connected unit
open(47, file="flush_06.tmp", status="replace")
write(47, "(a)") "hello"
call flush(47)
call flush_twice(47)
rewind(47)
read(47, "(a)") line
if (line /= "hello") error stop 2
close(47, status="delete")
call flush(47)
call flush()
print *, "ok"
contains
    subroutine flush_twice(u)
        integer, intent(in) :: u
        call flush(u)
        block
            call flush(u + 1)
        end block
    end subroutine
end program
