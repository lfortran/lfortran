module coarray_module_allocate_01_m
    implicit none
    integer, allocatable :: mc[:]
    integer, allocatable :: marr(:)[:]
contains
    subroutine foo()
        ! module coarrays used in the same unit is fine
        allocate(mc[*])
        allocate(marr(10)[*])
        deallocate(mc)
        deallocate(marr)
    end subroutine
end module

program coarray_module_allocate_01
    use coarray_module_allocate_01_m
    implicit none
    integer, allocatable :: local_co[:]

    ! module coarrays used from another unit -> ERROR
    allocate(mc[*])
    allocate(marr(10)[*])
    deallocate(mc)
    deallocate(marr)

    ! a coarray declared in the same unit is fine
    allocate(local_co[*])
    deallocate(local_co)
end program
