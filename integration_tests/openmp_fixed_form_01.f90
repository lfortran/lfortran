      program openmp_fixed_form_01
      implicit none
      integer :: n1, n2, n3, n4, s, k, m, i, bad
      integer, save :: tp
!$omp threadprivate(tp)

      n1 = 0
      n2 = 0
      n3 = 0
      n4 = 0
      s = 0
      k = 0
      m = 0
      bad = 0

c     Basic !$omp sentinel
!$omp parallel num_threads(2) reduction(+:n1)
      n1 = n1 + 1
!$omp end parallel

c     c$omp sentinel with continuation, trailing comment, and
c     intervening comment / blank lines
c$omp parallel num_threads(2) ! trailing comment before continuation
c     comment line between directive lines

c$omp& reduction(+:n2)
      n2 = n2 + 1
c$omp end parallel

c     *$omp sentinel with text past column 72 ignored
*$omp parallel num_threads(2) reduction(+:n3)                           IGNORED_PAST_COL_72
      n3 = n3 + 1
*$OMP END PARALLEL

c     Column 6 '0' on initial line and '+'/'1' on continuation lines
C$OMP0PARALLEL
c$omp+num_threads(2)
*$OmP1reduction(+:n4)
      n4 = n4 + 1
!$OMP0END PARALLEL

c     !$omp parallel do with labeled DO loop and threadprivate
!$omp parallel do num_threads(2) reduction(+:s)
      do 10 i = 1, 10
        tp = i
        s = s + tp
   10 continue
!$omp end parallel do

c     Blank and comment-only !$omp lines are ignored
!$omp
!$omp   ! comment only

c     Conditional compilation sentinels: !$, c$, C$, *$
!$    k = k + 1
c$    k = k + 2
C$   0k = k + 4
*$    k = k + 8
!$ 20 m = m + 1
      if (m .lt. 2) goto 20
      m = m
!$   &+ 10
c$   ++ 20
!$    m = m
     &+ 100

c     Non-sentinel comments must remain ignored
c$Id: openmp_fixed_form_01.f90 $
!$acc parallel
*$foo bar
c$1a  k = 999
  !$  k = 999
  !$omp parallel num_threads(2) reduction(+:bad)
      bad = bad + 1
  !$omp end parallel

      print *, n1, n2, n3, n4, s, k, m, bad
      if (n1 .ne. 2) error stop 1
      if (n2 .ne. 2) error stop 2
      if (n3 .ne. 2) error stop 3
      if (n4 .ne. 2) error stop 4
      if (s .ne. 55) error stop 5
      if (k .ne. 15) error stop 6
      if (m .ne. 132) error stop 7
      if (bad .ne. 1) error stop 8
      end program openmp_fixed_form_01
