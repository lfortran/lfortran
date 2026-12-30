module global_init_guard_01_m
implicit none
integer, target :: t(3) = [1, 2, 3]
integer, pointer :: p(:) => t
end module
