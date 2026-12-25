! Large (> 1 MB) module DATA arrays stay in .bss and initialize at runtime
! via the module's global_init, while small (<= 1 MB) module DATA arrays
! remain statically initialized.
module data_module_array_01_mod
implicit none
integer, parameter :: m = 300000
integer, private :: i
integer :: pub_ones(m)
integer :: pub_runs(m)
real(8) :: pub_sparse(m)
integer :: pub_small(4)
integer, private :: priv_ones(m)
real(8), private :: priv_sparse(m)

data pub_ones /m*1/
data pub_runs /100000*1, 200000*2/
data pub_sparse(3) /7d0/
data pub_sparse(10:12) /10d0, 20d0, 30d0/
data (pub_sparse(i), i=20,22) /3*5d0/
data pub_small /11, 22, 33, 44/
data priv_ones /m*9/
data priv_sparse(5) /-3.5d0/

contains

    subroutine check_private()
        if (priv_ones(1) /= 9 .or. priv_ones(m) /= 9) error stop 201
        if (priv_sparse(5) /= -3.5d0 .or. priv_sparse(1) /= 0d0 .or. priv_sparse(m) /= 0d0) error stop 202
        priv_ones(1) = 42
        priv_sparse(5) = 8.25d0
    end subroutine

    subroutine check_private_mutated()
        if (priv_ones(1) /= 42 .or. priv_ones(m) /= 9) error stop 203
        if (priv_sparse(5) /= 8.25d0) error stop 204
    end subroutine

end module

program data_module_array_01
use data_module_array_01_mod
implicit none

if (pub_ones(1) /= 1 .or. pub_ones(m) /= 1) error stop 1
if (sum(pub_ones) /= m) error stop 2
if (pub_runs(1) /= 1 .or. pub_runs(100000) /= 1) error stop 3
if (pub_runs(100001) /= 2 .or. pub_runs(m) /= 2) error stop 4
if (pub_sparse(3) /= 7d0 .or. pub_sparse(1) /= 0d0 .or. pub_sparse(m) /= 0d0) error stop 5
if (any(pub_sparse(10:12) /= [10d0, 20d0, 30d0])) error stop 6
if (any(pub_sparse(20:22) /= [5d0, 5d0, 5d0])) error stop 7
if (any(pub_small /= [11, 22, 33, 44])) error stop 8

pub_ones(1) = -1
if (pub_ones(1) /= -1 .or. pub_ones(2) /= 1) error stop 9

call check_private()
call check_private_mutated()
end program
