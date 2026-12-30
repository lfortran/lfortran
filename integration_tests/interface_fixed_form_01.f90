      module shifted_values
      implicit none
      integer, parameter :: rk = kind(1d0)

      interface combine
      module procedure add_offset
      real(rk) function twice(v)
      import rk
      real(rk), intent(in) :: v
      end function
      end interface

      abstract interface
      pure integer function counter(k)
      integer, intent(in) :: k
      end function counter
      end interface

      contains

      real(rk) function add_offset(v, n)
      real(rk), intent(in) :: v
      integer, intent(in) :: n
      add_offset = v + n
      end function

C     The interface body has a type prefix with a kind selector
      real(rk) function evaluate(func, v)
      interface
         real(rk) function func(v, step)
         import rk
         real(rk), intent(in) :: v
         integer, intent(in) :: step
         end function func
         subroutine finish(total)
         import rk
         real(rk), intent(inout) :: total
         end
      end interface
      real(rk), intent(in) :: v
      evaluate = func(v, 1) + func(v, 2)
      call finish(evaluate)
      end function

      integer function total(c, n)
      procedure(counter) :: c
      integer, intent(in) :: n
      integer :: i
      total = 0
      do 10 i = 1, n
         total = total + c(i)
   10 continue
      end function

      pure integer function triple(k)
      integer, intent(in) :: k
      triple = 3*k
      end function

      end module

      program interface_fixed_form_01
      use shifted_values
      implicit none
      interface
         integer function answer()
         end function
         double precision function half(v)
         double precision, intent(in) :: v
         end
         logical function is_even(k)
         integer, intent(in) :: k
         end function is_even
         character(len=3) function code(k)
         integer, intent(in) :: k
         end function
         recursive integer function fact(k) result(f)
         integer, intent(in) :: k
         end function
         function plain(k)
         integer, intent(in) :: k
         integer :: plain
         end function
      end interface

      if (answer() /= 42) error stop 1
      if (abs(half(5d0) - 2.5d0) > 1d-15) error stop 2
      if (.not. is_even(4) .or. is_even(7)) error stop 3
      if (code(1) /= 'one' .or. code(2) /= 'two') error stop 4
      if (fact(5) /= 120) error stop 5
      if (plain(3) /= 30) error stop 6
      if (abs(combine(1.5_rk) - 3) > 1d-15) error stop 7
      if (abs(combine(1.5_rk, 2) - 3.5_rk) > 1d-15) error stop 8
      if (abs(evaluate(scaled, 2._rk) - 106) > 1d-12) error stop 9
      if (total(triple, 4) /= 30) error stop 10
      print *, 'ok'

      contains

      real(rk) function scaled(v, step)
      real(rk), intent(in) :: v
      integer, intent(in) :: step
      scaled = v*step
      end function

      end program

      integer function answer()
      answer = 42
      end function

      double precision function half(v)
      double precision, intent(in) :: v
      half = v/2
      end function

      logical function is_even(k)
      integer, intent(in) :: k
      is_even = mod(k, 2) == 0
      end function

      character(len=3) function code(k)
      integer, intent(in) :: k
      code = 'two'
      if (k == 1) code = 'one'
      end function

      recursive integer function fact(k) result(f)
      integer, intent(in) :: k
      f = 1
      if (k > 1) f = k*fact(k - 1)
      end function

      integer function plain(k)
      integer, intent(in) :: k
      plain = 10*k
      end function

      double precision function twice(v)
      double precision, intent(in) :: v
      twice = 2*v
      end function

      subroutine finish(total)
      double precision, intent(inout) :: total
      total = total + 100
      end subroutine
