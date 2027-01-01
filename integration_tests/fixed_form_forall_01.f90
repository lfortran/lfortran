      program fixed_form_forall_01
      implicit none
      integer, parameter :: n = 4, nsd = 2
      integer :: i, j, k, ispin
      integer :: a(n), b(n), c(n), d(n)
      real :: y(n), cof(n), drho(n, nsd), rhoatm(n)
      logical :: flag

      do j = 1, n
        forall(k = 1:n) y(k) = real(j * k)
        cof(j) = sum(y)
      enddo
      if (any(abs(cof - (/ 10.0, 20.0, 30.0, 40.0 /)) > 1.0e-5))
     .  error stop 1

      drho = 1.0
      rhoatm = (/ 2.0, 4.0, 6.0, 8.0 /)
      flag = .true.
      if (flag) then
        forall(ispin = 1:nsd)
     .    drho(:, ispin) = drho(:, ispin) + rhoatm(:) * 0.5
      endif
      if (any(abs(drho(:, 1) - (/ 2.0, 3.0, 4.0, 5.0 /)) > 1.0e-5))
     .  error stop 2
      if (any(abs(drho(:, 2) - (/ 2.0, 3.0, 4.0, 5.0 /)) > 1.0e-5))
     .  error stop 3

      a = (/ -1, 2, -3, 4 /)
      b = 0
      forall(i = 1:n, a(i) > 0) b(i) = a(i) * 2
      if (any(b /= (/ 0, 4, 0, 8 /))) error stop 4

      c = 0
      d = 0
      forall (i = 1:n)
        c(i) = i * 3
        d(i) = c(i) + 1
      end forall
      if (any(c /= (/ 3, 6, 9, 12 /))) error stop 5
      if (any(d /= (/ 4, 7, 10, 13 /))) error stop 6

      forall (i = 1:n, mod(i, 2) == 0)
        d(i) = -d(i)
      endforall
      if (any(d /= (/ 4, -7, 10, -13 /))) error stop 7

      print *, "ok"
      end program fixed_form_forall_01
