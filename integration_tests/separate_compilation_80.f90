program separate_compilation_80
    use separate_compilation_80_base, only: alloc_status, alloc_errmsg
    use separate_compilation_80_mod, only: alloc_and_dealloc
    implicit none
    call alloc_and_dealloc()
    if (alloc_status /= 0) error stop 3
    if (trim(alloc_errmsg) /= "unchanged") error stop 4
    print *, alloc_status, trim(alloc_errmsg)
end program
