program arena_automatic_arrays_02
  ! Each iteration's ASSOCIATE (and BLOCK) allocates the array constructor
  ! temporaries from the arena and gives them back at its end, so every
  ! iteration reuses the storage of the previous one. The result of one
  ! iteration must not be read from storage a later iteration overwrote.
  implicit none
  integer, parameter :: n = 4
  integer :: d(n), e(n), i

  do i = 1, n
    associate (t => [i, i + 1])
      d(i) = t(1) + t(2)
    end associate
  end do
  if (sum(d) /= 24) error stop "associate sum"
  if (d(1) /= 3) error stop "associate first"
  if (d(n) /= 9) error stop "associate last"

  do concurrent (i = 1:n)
    block
      associate (t => [i, 2 * i, 3 * i])
        e(i) = t(1) + t(2) + t(3)
      end associate
    end block
  end do
  if (sum(e) /= 60) error stop "block sum"
  if (e(1) /= 6) error stop "block first"
  if (e(n) /= 24) error stop "block last"

  print *, "PASS"
end program arena_automatic_arrays_02
