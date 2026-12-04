#define N 5
      program fixed_form_directive_01
c     Without --cpp, a line with `#` in column 1 is ignored with a
c     warning, so every statement below is executed
      implicit none
      integer :: i, j
#ifdef FOO
      i = 1
#else
      i = 2
#endif
      j = 10 *
#pragma omp parallel
     & i
#unknown directive
      call sub(j)
      print *, i, j
      if (i /= 2) error stop
      if (j /= 21) error stop
      end program
#ifndef BAR
      subroutine sub(k)
      integer, intent(inout) :: k
#undef N
      k = k + 1
      end subroutine
#endif
