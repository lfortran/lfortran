c     The run-time traceback of fixed-form source must report the lines
c     of the original file, not of the prescanned code (#19633)
      program runtime_stacktrace_02
      implicit none
c     comment line 5
      call check(6)
      contains
      subroutine check(i)
      integer, intent(in) :: i
      integer j
      j = i +
     &    1
      if (j == 7) error stop "stop on line 13"
      end subroutine
      end program
