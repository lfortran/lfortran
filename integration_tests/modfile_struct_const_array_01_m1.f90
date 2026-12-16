module modfile_struct_const_array_01_m1
    implicit none
    type :: flag
        integer :: value
    end type
    type(flag), parameter :: overflow = flag(2)
    type(flag), parameter :: underflow = flag(4)
    type(flag), parameter :: all_flags(3) = [flag(1), overflow, underflow]
end module
