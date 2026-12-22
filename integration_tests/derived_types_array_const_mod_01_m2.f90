module derived_types_array_const_mod_01_m2
    use derived_types_array_const_mod_01_m1, only: outer_t, a1
    implicit none
    private
    type(outer_t), parameter, public :: a2(2, 1) = reshape(a1, [2, 1])
end module
