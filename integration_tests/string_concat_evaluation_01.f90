module string_concat_evaluation_01_mod
   implicit none
   type :: scanner
      character(:), allocatable :: buf
      integer :: pos = 1
   contains
      procedure :: take
   end type
contains
   function take(this, n) result(res)
      class(scanner), intent(inout) :: this
      integer, intent(in) :: n
      character(:), allocatable :: res
      res = this%buf(this%pos:this%pos+n-1)
      this%pos = this%pos + n
   end function

   subroutine check_char1_dummy(c, suffix, expected)
      character(len=1), intent(in) :: c
      character(:), allocatable, intent(in) :: suffix
      character(*), intent(in) :: expected
      character(:), allocatable :: out
      out = c // suffix
      if (out /= expected) error stop 10
      if (len(out) /= len(expected)) error stop 11
   end subroutine
end module

program string_concat_evaluation_01
   use string_concat_evaluation_01_mod
   implicit none
   integer :: calls
   character(:), allocatable :: s, suffix
   type(scanner) :: sc
   integer :: i

   ! 1. RHS deferred-length function with side effects in a loop
   calls = 0
   s = ''
   do i = 1, 3
      s = s // next_piece()
   end do
   if (calls /= 3) error stop 1
   if (s /= 'abcc') error stop 2

   ! 2. Both operands are deferred-length functions with side effects
   calls = 0
   s = next_piece() // next_piece()
   if (calls /= 2) error stop 3
   if (s /= 'abc') error stop 4

   ! 3. Chained nested concatenation
   calls = 0
   s = next_piece() // '-' // next_piece() // next_piece()
   if (calls /= 3) error stop 5
   if (s /= 'a-bcc') error stop 6

   ! 4. Type-bound procedure mutating intent(inout) object in a loop
   sc%buf = '2004-ab'
   sc%pos = 1
   s = ''
   s = s // sc%take(4)
   s = s // sc%take(1)
   s = s // sc%take(2)
   if (sc%pos /= 8) error stop 7
   if (s /= '2004-ab') error stop 8

   ! 5. Fixed-length character(1) dummy with longer actual + deferred-length RHS
   suffix = 'xyz'
   call check_char1_dummy('Upper', suffix, 'Uxyz')

   print *, 'ok'
contains
   function next_piece() result(res)
      character(:), allocatable :: res
      calls = calls + 1
      if (calls == 1) then
         res = 'a'
      else if (calls == 2) then
         res = 'bc'
      else
         res = 'c'
      end if
   end function
end program
