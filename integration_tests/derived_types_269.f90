program derived_types_269
    use derived_types_269_m2, only: fill
    implicit none
    integer :: a(3)
    a = 0
    call fill(a)
    if (any(a /= 42)) error stop 1
    print *, "ok"
end program
