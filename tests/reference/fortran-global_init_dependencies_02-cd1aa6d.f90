module global_init_dependencies_02_a
implicit none
integer(4), dimension(300), save :: a

contains

subroutine __lfortran_global_init_global_init_dependencies_02_a()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        a = 1
    end if
end subroutine __lfortran_global_init_global_init_dependencies_02_a

end module global_init_dependencies_02_a

module global_init_dependencies_02_b
use global_init_dependencies_02_a, only: a
implicit none
integer(4), dimension(300), save :: b

contains

subroutine __lfortran_global_init_global_init_dependencies_02_b()
    use global_init_dependencies_02_a, only: __lfortran_global_init_global_init_dependencies_02_a
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __lfortran_global_init_global_init_dependencies_02_a()
        b = 2
    end if
end subroutine __lfortran_global_init_global_init_dependencies_02_b

end module global_init_dependencies_02_b

program global_init_dependencies_02
use global_init_dependencies_02_a, only: a
use global_init_dependencies_02_b, only: b
implicit none
call __lfortran_global_init_global_init_dependencies_02()
print *, a(1), b(1)

contains

subroutine __lfortran_global_init_global_init_dependencies_02()
    use global_init_dependencies_02_a, only: __lfortran_global_init_global_init_dependencies_02_a
    use global_init_dependencies_02_b, only: __lfortran_global_init_global_init_dependencies_02_b
    call __lfortran_global_init_global_init_dependencies_02_a()
    call __lfortran_global_init_global_init_dependencies_02_b()
end subroutine __lfortran_global_init_global_init_dependencies_02

end program global_init_dependencies_02
