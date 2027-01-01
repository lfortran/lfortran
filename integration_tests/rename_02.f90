! RENAME GNU extension intrinsic function.
program rename_02
implicit none
character(len=64) :: src, dst, line
integer :: u, rcode
logical :: ex_src, ex_dst

src = "rename_02_a.txt"
dst = "rename_02_b.txt"

open(newunit=u, file=trim(src), status="replace", action="write")
write(u, "(a)") "hello rename fn"
close(u)

rcode = rename(src, dst)
if (rcode /= 0) error stop 1
inquire(file=trim(src), exist=ex_src)
inquire(file=trim(dst), exist=ex_dst)
if (ex_src) error stop 2
if (.not. ex_dst) error stop 3

open(newunit=u, file=trim(dst), status="old", action="read")
read(u, "(a)") line
close(u, status="delete")
if (trim(line) /= "hello rename fn") error stop 4

rcode = rename("no_such_rename_02_file.txt", "rename_02_err.txt")
if (rcode == 0) error stop 5

print *, "ok"
end program rename_02
