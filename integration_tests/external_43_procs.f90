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
    type :: label_t
        character(len=2) :: name
        integer :: id
    end type label_t
    type(label_t) :: labels(2) = label_t("ab", 3)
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
    type :: tag_t
        character(len=3) :: name
        integer :: id
    end type tag_t
    type(tag_t) :: tags(2) = tag_t("xyz", 10)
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
    use external_43_sizes, only: n, work, fill_work, labels
    implicit none
    real, intent(out) :: s
    call fill_work(4)
    s = sum(work) + real(n) + real(sum(labels%id))
    if (labels(2)%name /= "ab") error stop
end subroutine work_sum

subroutine count_twice()
    use external_43_shared, only: bump, history, tags
    implicit none
    call bump()
    call bump()
    allocate(history(2))
    history = [1, 2] + tags%id - 10
end subroutine count_twice
