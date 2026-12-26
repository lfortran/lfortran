module global_init_dependencies_01_a
integer :: a(300) = 1
end module

module global_init_dependencies_01_b
use global_init_dependencies_01_a
end module

module global_init_dependencies_01_c
use global_init_dependencies_01_b
integer :: c(300) = 2
interface
    module subroutine s()
    end subroutine
end interface
end module

submodule (global_init_dependencies_01_c) global_init_dependencies_01_d
integer :: d(300) = 3
contains
    module subroutine s()
        print *, a(1), c(1), d(1)
    end subroutine
end submodule
