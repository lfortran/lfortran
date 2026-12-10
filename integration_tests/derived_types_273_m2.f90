module derived_types_273_m2
    use derived_types_273_m1, only: t1 => t
    implicit none
    type t
        type(t1) :: b = t1()
    end type t
end module derived_types_273_m2
