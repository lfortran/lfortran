module derived_types_272_m0
    implicit none
    type t
        integer :: x = 42
    end type t
end module derived_types_272_m0

module derived_types_272_m1
    use derived_types_272_m0, only: t0 => t
    implicit none
    type t
        type(t0) :: a = t0()
    end type t
end module derived_types_272_m1

module derived_types_272_m2
    use derived_types_272_m1, only: t1 => t
    implicit none
    type t
        type(t1) :: b = t1()
    end type t
end module derived_types_272_m2

module derived_types_272_m3
    use derived_types_272_m2, only: t2 => t
    implicit none
    type t
        type(t2) :: c = t2()
    end type t
end module derived_types_272_m3

program derived_types_272
    use derived_types_272_m2, only: t_m2 => t
    use derived_types_272_m3, only: t_m3 => t
    implicit none
    type(t_m2) :: v
    type(t_m3) :: w
    if (v%b%a%x /= 42) error stop 1
    if (w%c%b%a%x /= 42) error stop 2
    print *, v%b%a%x, w%c%b%a%x
end program derived_types_272
