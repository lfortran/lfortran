module derived_types_array_const_mod_01_m1
    implicit none
    type :: inner_t
        integer :: a = 1
    end type
    type :: outer_t
        type(inner_t) :: inn
    end type
    type(outer_t), parameter :: a1(2) = [outer_t(inner_t(10)), outer_t(inner_t(20))]
end module
