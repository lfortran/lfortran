module global_init_dependencies_02_a
integer :: a(300) = 1
end module

module global_init_dependencies_02_b
use global_init_dependencies_02_a
integer :: b(300) = 2
end module

program global_init_dependencies_02
use global_init_dependencies_02_b
print *, a(1), b(1)
end program
