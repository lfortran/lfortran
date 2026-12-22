#define NTHREADS 2
#define ADD_VAL 5
#define BAD_VAL 999
      program openmp_fixed_form_02
      implicit none
      integer :: n1, n2, n3, k
      n1 = 0
      n2 = 0
      n3 = 0
      k = 0
!$omp parallel num_threads(NTHREADS) reduction(+:n1)
      n1 = n1 + 1
!$omp end parallel
c$omp parallel num_threads(NTHREADS)
c$omp& reduction(+:n2)
      n2 = n2 + 1
c$omp end parallel
*$omp parallel num_threads(NTHREADS) reduction(+:n3) ! BAD_VAL
      n3 = n3 + 1
*$omp end parallel
!$    k = k + ADD_VAL
c$    k = k + ADD_VAL
*$    k = k + ADD_VAL
c$Id: BAD_VAL
  !$  k = BAD_VAL
      print *, n1, n2, n3, k
      if (n1 .ne. 2) error stop 1
      if (n2 .ne. 2) error stop 2
      if (n3 .ne. 2) error stop 3
      if (k .ne. 15) error stop 4
      end program openmp_fixed_form_02
