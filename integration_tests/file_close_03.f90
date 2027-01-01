program file_close_03
   ! Trailing blanks in the value of STATUS= in CLOSE do not matter, so a
   ! character variable longer than the value can be used.
   implicit none
   character(len=7) :: del
   character(len=10) :: keep
   character(len=*), parameter :: file_name = "file_close_03.txt"
   integer :: ios, n
   logical :: ex

   del = "delete"
   keep = "keep"

   open(unit=10, file=file_name, status="replace")
   write(10, *) 42
   close(unit=10, status=keep)
   inquire(file=file_name, exist=ex)
   if (.not. ex) error stop 1

   open(unit=10, file=file_name, status="old")
   read(10, *) n
   if (n /= 42) error stop 2
   close(unit=10, status=del)
   inquire(file=file_name, exist=ex)
   if (ex) error stop 3

   open(unit=10, file=file_name, status="replace")
   close(unit=10, status="Delete   ", iostat=ios)
   if (ios /= 0) error stop 4
   inquire(file=file_name, exist=ex)
   if (ex) error stop 5
end program file_close_03
