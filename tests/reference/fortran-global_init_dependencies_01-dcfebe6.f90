module global_init_dependencies_01_a
implicit none
integer(4), dimension(300), save :: a

contains

subroutine __lfortran_global_init_global_init_dependencies_01_a()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        a = 1
    end if
end subroutine __lfortran_global_init_global_init_dependencies_01_a

end module global_init_dependencies_01_a

module global_init_dependencies_01_b
use global_init_dependencies_01_a, only: a
implicit none
end module global_init_dependencies_01_b

module global_init_dependencies_01_c
use global_init_dependencies_01_a, only: a
implicit none
integer(4), dimension(300), save :: c
interface
    subroutine s()
    end subroutine s
end interface

contains

subroutine __lfortran_global_init_global_init_dependencies_01_c()
    use global_init_dependencies_01_a, only: __lfortran_global_init_global_init_dependencies_01_a
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __lfortran_global_init_global_init_dependencies_01_a()
        c = 2
    end if
end subroutine __lfortran_global_init_global_init_dependencies_01_c

end module global_init_dependencies_01_c

module global_init_dependencies_01_d
use global_init_dependencies_01_a, only: a
use global_init_dependencies_01_c, only: c
implicit none
integer(4), dimension(300), save :: d

contains

subroutine __lfortran_global_init_global_init_dependencies_01_c@global_init_dependencies_01_d()
    use global_init_dependencies_01_c, only: __lfortran_global_init_global_init_dependencies_01_c
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __lfortran_global_init_global_init_dependencies_01_c()
        d = 3
    end if
end subroutine __lfortran_global_init_global_init_dependencies_01_c@global_init_dependencies_01_d

subroutine s()
    print *, a(1), c(1), d(1)
end subroutine s

end module global_init_dependencies_01_d

