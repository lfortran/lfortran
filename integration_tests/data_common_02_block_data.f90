subroutine data_common_02_change()
implicit none
integer :: n, a(3)
common /data_common_02_blk/ n, a
n = n + 100
end subroutine

block data data_common_02_values
implicit none
integer :: m, k
common /data_common_02_other/ m, k
data k /21/
end block data
