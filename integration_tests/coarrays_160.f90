program coarrays_160
  implicit none

  ! Both source and target must be allocatable coarrays of the same corank
  real, allocatable :: src_arr(:,:)[:,:]
  real, allocatable :: dst_arr(:,:)[:,:]

  ! Explicitly allocate dst_arr FIRST with different bounds, cobounds, and data
  allocate(dst_arr(1:2, 1:2)[100:101, 200:*])
  dst_arr = -77.0

  ! Allocate source coarray with bounds (10:12, 20:23) and cobounds [30:31, 40:*]
  allocate(src_arr(10:12, 20:23)[30:31, 40:*])

  ! Initialize values in src_arr across array elements
  src_arr = 1.0
  src_arr(10, 20) = 42.0
  src_arr(12, 23) = 99.0

  ! Move allocation, bounds, cobounds, and data from src_arr to dst_arr
  ! (move_alloc automatically deallocates the pre-existing dst_arr)
  call move_alloc(from=src_arr, to=dst_arr)

  ! Verify allocation status transfers
  if (allocated(src_arr)) error stop "Source array should be deallocated"
  if (.not. allocated(dst_arr)) error stop "Destination array allocation failed"

  ! Verify array bounds of dst_arr (transferred from src_arr)
  if (any(lbound(dst_arr) /= [10, 20])) error stop "Destination lower bound verification failed"
  if (any(ubound(dst_arr) /= [12, 23])) error stop "Destination upper bound verification failed"

  ! Verify values were successfully moved (overwriting old dst_arr data)
  if (dst_arr(10, 20) /= 42.0) error stop "Data verification failed at element (10,20)"
  if (dst_arr(12, 23) /= 99.0) error stop "Data verification failed at element (12,23)"
  if (dst_arr(11, 21) /= 1.0)  error stop "Data verification failed at element (11,21)"

  ! Verification checks involving cobounds
  if (lcobound(dst_arr, 1) /= 30) error stop "Lower cobound 1 verification failed"
  if (ucobound(dst_arr, 1) /= 31) error stop "Upper cobound 1 verification failed"
  if (lcobound(dst_arr, 2) /= 40) error stop "Lower cobound 2 verification failed"

  ! Cleanup destination coarray
  deallocate(dst_arr)

end program coarrays_160
