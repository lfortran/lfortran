! Host-associated module and enclosing-scope scalars in OpenMP regions (#18539).
module openmp_host_assoc_scalar_01_m
  implicit none
  integer, parameter :: k_param = 2
  integer :: n = 8
  integer :: lo = 2
  integer :: hi = 7
  integer :: bias = 3
  integer :: counter = 0
  integer :: acc = 0
  integer :: fp = 10
  integer :: pv = 99
  real :: scale = 0.5
contains
  subroutine halve_with_mod_bound(s)
    real, intent(inout) :: s(:)
    integer :: i
    !$omp parallel do
    do i = 1, n
      s(i) = scale * s(i)
    end do
    !$omp end parallel do
  end subroutine halve_with_mod_bound

  subroutine bounds_and_body_scalars(a)
    integer, intent(inout) :: a(:)
    integer :: i
    counter = 0
    !$omp parallel do
    do i = lo, hi
      a(i) = i * k_param + bias
      !$omp critical
      counter = counter + 1
      !$omp end critical
    end do
    !$omp end parallel do
  end subroutine bounds_and_body_scalars

  subroutine expr_bound_and_clauses(a)
    integer, intent(inout) :: a(:)
    integer :: i
    acc = 5
    fp = 10
    pv = 99
    !$omp parallel do reduction(+:acc) firstprivate(fp) private(pv)
    do i = 1, n - k_param
      pv = i + fp
      a(i) = pv
      acc = acc + i
    end do
    !$omp end parallel do
  end subroutine expr_bound_and_clauses

  subroutine parallel_then_do(a)
    integer, intent(inout) :: a(:)
    integer :: i
    acc = 0
    !$omp parallel
    !$omp do reduction(+:acc)
    do i = lo, hi
      a(i) = i + bias
      acc = acc + a(i)
    end do
    !$omp end do
    !$omp end parallel
  end subroutine parallel_then_do

  subroutine block_and_task()
    integer :: i, local_sum
    counter = 0
    local_sum = 0
    block
      integer :: b_extra
      b_extra = 1
      !$omp parallel do reduction(+:local_sum)
      do i = 1, n
        local_sum = local_sum + bias + b_extra
      end do
      !$omp end parallel do
    end block
    if (local_sum /= n * (bias + 1)) error stop 10

    !$omp parallel num_threads(2)
    !$omp single
      !$omp task shared(counter) firstprivate(bias)
      !$omp critical
      counter = counter + bias
      !$omp end critical
      !$omp end task
      !$omp taskwait
    !$omp end single
    !$omp end parallel
    if (counter /= bias) error stop 11
  end subroutine block_and_task

  subroutine simd_host_private(a)
    integer, intent(inout) :: a(:)
    integer :: i
    pv = 99
    !$omp simd private(pv)
    do i = 1, n
      pv = i * 3
      a(i) = pv
    end do
    !$omp end simd
  end subroutine simd_host_private
end module openmp_host_assoc_scalar_01_m

program openmp_host_assoc_scalar_01
  use openmp_host_assoc_scalar_01_m
  implicit none
  real :: s(8)
  integer :: a(8), i, host_n, host_bias

  s = 1.0
  call halve_with_mod_bound(s)
  if (abs(sum(s) - 4.0) > 1.0e-6) error stop 1

  a = 0
  call bounds_and_body_scalars(a)
  if (counter /= (hi - lo + 1)) error stop 2
  if (a(1) /= 0 .or. a(8) /= 0) error stop 3
  do i = lo, hi
    if (a(i) /= i * k_param + bias) error stop 4
  end do

  a = 0
  call expr_bound_and_clauses(a)
  if (fp /= 10) error stop 5
  !$ if (pv /= 99) error stop 6
  if (acc /= 5 + (6 * 7) / 2) error stop 7
  do i = 1, n - k_param
    if (a(i) /= i + 10) error stop 8
  end do

  ! Also verify use-associated module variable in a clause in the main program
  acc = 0
  !$omp parallel do reduction(+:acc)
  do i = 1, n
    acc = acc + i
  end do
  !$omp end parallel do
  if (acc /= (n * (n + 1)) / 2) error stop 13

  a = 0
  call parallel_then_do(a)
  if (acc /= sum([(i + bias, i = lo, hi)])) error stop 9

  call block_and_task()

  host_n = 6
  host_bias = 4
  a = 0
  call contained_worker(a)
  do i = 1, host_n
    if (a(i) /= i + host_bias) error stop 12
  end do

  ! Verify !$omp simd private(...) with host- and use-associated module scalars
  a = 0
  call simd_host_private(a)
  !$ if (pv /= 99) error stop 14
  do i = 1, n
    if (a(i) /= i * 3) error stop 15
  end do

  a = 0
  pv = 99
  !$omp simd private(pv)
  do i = 1, n
    pv = i * 2
    a(i) = pv
  end do
  !$omp end simd
  !$ if (pv /= 99) error stop 16
  do i = 1, n
    if (a(i) /= i * 2) error stop 17
  end do

  print *, "ok"
contains
  subroutine contained_worker(arr)
    integer, intent(inout) :: arr(:)
    integer :: j
    !$omp parallel do
    do j = 1, host_n
      arr(j) = j + host_bias
    end do
    !$omp end parallel do
  end subroutine contained_worker
end program openmp_host_assoc_scalar_01
