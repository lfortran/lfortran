! A deferring twin whose launch comes after a label that follows a `return`,
! after a named block left by `exit`, or inside `select type` leaves that
! launch pending for its caller, which waits for it before the output
! statement that reads the array. Each procedure launches nothing on its
! first call.
module gpu_deferred_sync_13_m
implicit none
type :: base
    integer :: n = 0
end type
type, extends(base) :: ext
    integer :: m = 0
end type
integer :: marr(4096)
contains
    subroutine after_label(a, flag)
        integer, intent(inout) :: a(:)
        integer, intent(in) :: flag
        integer :: i
        if (flag == 1) goto 10
        return
10      continue
        do concurrent (i = 1:size(a))
            a(i) = a(i) + 100
        end do
    end subroutine

    subroutine after_block(a, flag)
        integer, intent(inout) :: a(:)
        integer, intent(in) :: flag
        integer :: i
        blk: block
            if (flag == 1) exit blk
            return
        end block blk
        do concurrent (i = 1:size(a))
            a(i) = a(i) + 200
        end do
    end subroutine

    subroutine in_select_type(obj)
        class(base), intent(in) :: obj
        integer :: i
        select type (obj)
        type is (ext)
            do concurrent (i = 1:size(marr))
                marr(i) = marr(i) + i
            end do
        class default
            do concurrent (i = 1:size(marr))
                marr(i) = marr(i) - i
            end do
        end select
    end subroutine
end module

program gpu_deferred_sync_13
use gpu_deferred_sync_13_m
implicit none
integer, parameter :: n = 4096
integer :: a(n)
type(ext) :: e
type(base) :: b
a = 0
call after_label(a, 0)
print *, a(1), a(n)
if (a(1) /= 0 .or. a(n) /= 0) error stop 1
call after_label(a, 1)
print *, a(1), a(n)
if (a(1) /= 100 .or. a(n) /= 100) error stop 2
call after_block(a, 0)
print *, a(1), a(n)
if (a(1) /= 100 .or. a(n) /= 100) error stop 3
call after_block(a, 1)
print *, a(1), a(n)
if (a(1) /= 300 .or. a(n) /= 300) error stop 4
marr = 0
call in_select_type(e)
print *, marr(1), marr(n)
if (marr(1) /= 1 .or. marr(n) /= n) error stop 5
call in_select_type(b)
call in_select_type(b)
print *, marr(1), marr(n)
if (marr(1) /= -1 .or. marr(n) /= -n) error stop 6
print *, "ok"
end program
