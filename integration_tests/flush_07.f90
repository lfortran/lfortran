program flush_07
! A user's external procedure named FLUSH, declared with EXTERNAL, is called
! instead of the intrinsic subroutine
implicit none
integer :: n
external flush
n = 47
call flush(n)
if (n /= 48) error stop 1
call inner(flush)
if (n /= 49) error stop 2
print *, "ok"
contains
    subroutine inner(flush)
        external flush
        call flush(n)
    end subroutine
end program

subroutine flush(i)
implicit none
integer, intent(inout) :: i
i = i + 1
end subroutine
