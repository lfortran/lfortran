! CHDIR is a GNU extension subroutine. FLEUR calls it with a padded
! character component and with trim(adjustl(...)), and never as a function.
program chdir_01
implicit none
character(len=20) :: dir, blank
character(len=300) :: folder
character(4096) :: before, now
integer :: status, estat, cmdstat
integer(8) :: status8
type :: job
    character(len=20) :: directory
end type
type(job) :: jobs

call getcwd(before)
if (len_trim(before) == 0) error stop 1

jobs%directory = "."
call chdir(jobs%directory)
call getcwd(now)
if (trim(now) /= trim(before)) error stop 2

call execute_command_line("mkdir -p chdir_01_dir", exitstat=estat, cmdstat=cmdstat)
if (cmdstat /= 0 .or. estat /= 0) error stop 3

dir = "chdir_01_dir"
status = -1
call chdir(dir, status)
if (status /= 0) error stop 4
call getcwd(now)
if (index(trim(now), "chdir_01_dir") == 0) error stop 5
if (trim(now) == trim(before)) error stop 6

call chdir("../")
call getcwd(now)
if (trim(now) /= trim(before)) error stop 7

folder = "  chdir_01_dir"
call chdir(trim(adjustl(folder)), status)
if (status /= 0) error stop 8
call getcwd(now)
if (index(trim(now), "chdir_01_dir") == 0) error stop 9
call chdir(trim(before), status)
if (status /= 0) error stop 10
call getcwd(now)
if (trim(now) /= trim(before)) error stop 11

blank = " "
status = 0
call chdir(blank, status)
if (status == 0) error stop 12
call getcwd(now)
if (trim(now) /= trim(before)) error stop 13

status = 0
call chdir("no_such_chdir_01_dir", status)
if (status == 0) error stop 14
call getcwd(now)
if (trim(now) /= trim(before)) error stop 15

status8 = -1_8
call chdir(".", status8)
if (status8 /= 0_8) error stop 16

call chdir(name=".", status=status)
if (status /= 0) error stop 17

call execute_command_line("rmdir chdir_01_dir")
end program
