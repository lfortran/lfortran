module scope_dealloc_mod
    implicit none
contains
    subroutine early_return(flag)
        logical, intent(in) :: flag
        integer, allocatable :: a[:]
        allocate(a[*])
        a = 1
        if (flag) return
        a = 2
    end subroutine
    subroutine not_allocated(flag)
        logical, intent(in) :: flag
        integer, allocatable :: a[:]
        if (flag) allocate(a[*])
    end subroutine
    subroutine two_coarrays()
        integer, allocatable :: a[:]
        real, allocatable :: b(:)[:]
        allocate(a[*])
        allocate(b(10)[*])
    end subroutine
    subroutine explicit_dealloc()
        integer, allocatable :: a[:]
        allocate(a[*])
        deallocate(a)
    end subroutine
    subroutine saved_coarray()
        integer, allocatable, save :: a[:]
        if (.not. allocated(a)) allocate(a[*])
    end subroutine
    function with_result() result(r)
        integer :: r
        integer, allocatable :: a[:]
        allocate(a[*])
        a = 3
        r = a
    end function
end module

program coarray_scope_dealloc_01
    use scope_dealloc_mod
    implicit none
    integer :: r
    call early_return(.true.)
    call early_return(.false.)
    call not_allocated(.true.)
    call not_allocated(.false.)
    call two_coarrays()
    call explicit_dealloc()
    call saved_coarray()
    r = with_result()
    if (r /= 3) error stop 1
end program
