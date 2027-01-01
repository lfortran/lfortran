! RENAME is a GNU extension intrinsic subroutine.
program rename_01
implicit none
character(len=64) :: src, dst, blank, line
integer :: u, status
integer(8) :: status8
logical :: ex_src, ex_dst

src = "rename_01_a.txt"
dst = "rename_01_b.txt"

! Create initial source file
open(newunit=u, file=trim(src), status="replace", action="write")
write(u, "(a)") "hello rename"
close(u)

! 1. Two-argument subroutine form with padded character variables
call rename(src, dst)
inquire(file=trim(src), exist=ex_src)
inquire(file=trim(dst), exist=ex_dst)
if (ex_src) error stop 1
if (.not. ex_dst) error stop 2

open(newunit=u, file=trim(dst), status="old", action="read")
read(u, "(a)") line
close(u)
if (trim(line) /= "hello rename") error stop 3

! 2. Three-argument subroutine form with integer(4) status
src = "rename_01_c.txt"
status = -1
call rename(dst, src, status)
if (status /= 0) error stop 4
inquire(file=trim(dst), exist=ex_dst)
inquire(file=trim(src), exist=ex_src)
if (ex_dst) error stop 5
if (.not. ex_src) error stop 6

! 3. Keyword arguments and integer(8) status
dst = "rename_01_d.txt"
status8 = -1_8
call rename(path1=src, path2=dst, status=status8)
if (status8 /= 0_8) error stop 7
inquire(file=trim(src), exist=ex_src)
inquire(file=trim(dst), exist=ex_dst)
if (ex_src) error stop 8
if (.not. ex_dst) error stop 9

! Verify contents and clean up
open(newunit=u, file=trim(dst), status="old", action="read")
read(u, "(a)") line
close(u, status="delete")
if (trim(line) /= "hello rename") error stop 10

! 4. Failure: nonexistent source file
status = 0
call rename("no_such_rename_01_file.txt", "rename_01_err.txt", status)
if (status == 0) error stop 11

! 5. Failure: blank source path
blank = " "
status = 0
call rename(blank, "rename_01_err.txt", status)
if (status == 0) error stop 12

print *, "ok"
end program rename_01
