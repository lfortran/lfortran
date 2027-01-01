subroutine data_common_02_count(calls)
implicit none
integer, intent(out) :: calls
integer :: n, a(3), m, k
common /data_common_02_blk/ n, a
common /data_common_02_other/ m, k
data n /10/, a(2:3) /2*4/
n = n + 1
a(2) = a(2) + 1
m = m + 1
calls = n
end subroutine
