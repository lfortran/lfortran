! DATA after executable statements, or in a part of the program that is not
! executed, still initializes structures before the program starts
program data_component_11
implicit none
type :: rec
    character(3) :: c
    integer :: n
end type
type :: large
    integer :: n
    integer :: x(300000)
end type
type(rec) :: late, skipped, array(2), in_loop, in_branch
type(large) :: big
integer :: i, first, big_array(300000)
character(3) :: text
if (late%n /= 5 .or. late%c /= 'abc') error stop 1
data late%n, late%c /5, 'abc'/
if (array(1)%n /= 6 .or. array(2)%c /= 'def') error stop 2
data array(1)%n, array(2)%c /6, 'def'/
if (big%n /= 7 .or. big%x(300000) /= 8) error stop 3
data big%n, big%x(300000) /7, 8/
if (big_array(300000) /= 9 .or. text /= 'ghi') error stop 4
data big_array(300000), text /9, 'ghi'/
first = 1
if (first == 1) goto 10
data skipped%n, skipped%c /10, 'jkl'/
10 continue
if (skipped%n /= 10 .or. skipped%c /= 'jkl') error stop 5
do i = 1, 3
    in_loop%n = in_loop%n + 1
    data in_loop%n, in_loop%c /11, 'mno'/
end do
if (in_loop%n /= 14 .or. in_loop%c /= 'mno') error stop 6
if (first == 2) then
    data in_branch%n, in_branch%c /12, 'pqr'/
    first = 3
end if
if (in_branch%n /= 12 .or. in_branch%c /= 'pqr') error stop 7
call internal(5)
late%n = late%n + 1
call internal(6)
do i = 1, 2
    block
        type(rec) :: v
        if (v%n /= 12 + i .or. v%c /= 'stu') error stop 8
        data v%n, v%c /13, 'stu'/
        v%n = v%n + 1
    end block
end do
contains
    subroutine internal(n)
        integer, intent(in) :: n
        if (late%n /= n .or. late%c /= 'abc') error stop 9
    end subroutine
end program
