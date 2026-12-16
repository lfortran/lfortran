module bindc_runtime_clash_02_m
   use, intrinsic :: iso_c_binding, only: c_int
   implicit none
   integer(c_int), bind(c, name="last_index_used") :: last_index_used = 7_c_int
contains
   integer(c_int) function substring(a) bind(c, name="substring")
      integer(c_int), value :: a
      substring = a + 1_c_int
   end function substring

   integer(c_int) function create_stack(a) bind(c, name="create_stack")
      integer(c_int), value :: a
      create_stack = a + 2_c_int
   end function create_stack

   integer(c_int) function parse_fortran_format(a) bind(c, name="parse_fortran_format")
      integer(c_int), value :: a
      parse_fortran_format = a + 3_c_int
   end function parse_fortran_format

   integer(c_int) function store_unit_file(a) bind(c, name="store_unit_file")
      integer(c_int), value :: a
      store_unit_file = a + 4_c_int
   end function store_unit_file

   integer(c_int) function streql(a) bind(c, name="streql")
      integer(c_int), value :: a
      streql = a + 5_c_int
   end function streql

   integer(c_int) function print_into_string(a) bind(c, name="print_into_string")
      integer(c_int), value :: a
      print_into_string = a + 6_c_int
   end function print_into_string

   integer(c_int) function print_stacktrace_addresses(a) bind(c, name="print_stacktrace_addresses")
      integer(c_int), value :: a
      print_stacktrace_addresses = a + 7_c_int
   end function print_stacktrace_addresses

   integer(c_int) function dbg_report(a) bind(c, name="dbg_report")
      integer(c_int), value :: a
      dbg_report = a + 8_c_int
   end function dbg_report
end module bindc_runtime_clash_02_m

program bindc_runtime_clash_02
   use bindc_runtime_clash_02_m
   implicit none
   character(len=64) :: buf
   integer :: u, v

   if (last_index_used /= 7_c_int) error stop 1
   if (substring(10_c_int) /= 11_c_int) error stop 2
   if (create_stack(10_c_int) /= 12_c_int) error stop 3
   if (parse_fortran_format(10_c_int) /= 13_c_int) error stop 4
   if (store_unit_file(10_c_int) /= 14_c_int) error stop 5
   if (streql(10_c_int) /= 15_c_int) error stop 6
   if (print_into_string(10_c_int) /= 16_c_int) error stop 7
   if (print_stacktrace_addresses(10_c_int) /= 17_c_int) error stop 8
   if (dbg_report(10_c_int) /= 18_c_int) error stop 9

   write(buf, '(2(I3,1X),F6.2)') 1, 2, 3.25
   if (trim(buf) /= "  1   2   3.25") error stop 10

   open(newunit=u, status="scratch")
   write(u, '(I0)') 99
   rewind(u)
   read(u, *) v
   close(u)
   if (v /= 99) error stop 11
   if (last_index_used /= 7_c_int) error stop 12
end program bindc_runtime_clash_02
