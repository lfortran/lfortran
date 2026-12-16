module separate_compilation_80_base
    implicit none
    integer :: alloc_status = -1
    character(len=32) :: alloc_errmsg = "unchanged"
end module

module separate_compilation_80_mod
    use separate_compilation_80_base
    implicit none
contains
    subroutine alloc_and_dealloc()
        integer, allocatable :: a(:)
        allocate(a(3), stat=alloc_status, errmsg=alloc_errmsg)
        if (alloc_status /= 0) error stop 1
        a = [1, 2, 3]
        deallocate(a, stat=alloc_status, errmsg=alloc_errmsg)
        if (alloc_status /= 0) error stop 2
    end subroutine
end module
