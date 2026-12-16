module derived_types_273_m1
    use derived_types_273_m0, only: t0 => t
    implicit none
    type t
        type(t0) :: a = t0()
    end type t
end module derived_types_273_m1
