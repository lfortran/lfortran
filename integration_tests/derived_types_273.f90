program derived_types_273
    use derived_types_273_m2, only: t
    implicit none
    type(t) :: v
    if (v%b%a%x /= 42) error stop 1
    print *, v%b%a%x
end program derived_types_273
