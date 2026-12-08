! The main program in external_43.f90 uses external_43_shared but not
! external_43_sizes; both are used by the global procedures below.
module external_43_sizes
    implicit none
    type :: master_data
        integer :: idat = 200
    end type master_data
    type(master_data) :: masterdata
    integer, parameter :: value1 = 100
    integer :: n = 3
    real, allocatable :: work(:)
    integer, target :: weight = 6
    integer, pointer :: pweight => weight
contains
    subroutine fill_work(m)
        integer, intent(in) :: m
        allocate(work(m))
        work = real(n)
    end subroutine
end module external_43_sizes

module external_43_shared
    implicit none
    integer :: counter = 0
    integer, allocatable :: history(:)
    integer, target :: base = 10
    integer, pointer :: pbase => base
contains
    subroutine bump()
        counter = counter + 1
    end subroutine
end module external_43_shared

subroutine type_subroutine(ain, aout)
    use external_43_sizes, only: masterdata
    implicit none
    integer, intent(in) :: ain
    integer, intent(out) :: aout
    aout = ain + masterdata%idat
end subroutine type_subroutine

subroutine no_type_subroutine(ain, aout)
    use external_43_sizes, only: value1
    implicit none
    integer, intent(in) :: ain
    integer, intent(out) :: aout
    aout = ain + value1
end subroutine no_type_subroutine

subroutine work_sum(s)
    use external_43_sizes, only: n, work, fill_work, pweight
    implicit none
    real, intent(out) :: s
    call fill_work(4)
    s = sum(work) + real(n) + real(pweight)
end subroutine work_sum

subroutine count_twice()
    use external_43_shared, only: bump, history, pbase
    implicit none
    call bump()
    call bump()
    allocate(history(2))
    history = [1, 2] + pbase - 10
end subroutine count_twice
