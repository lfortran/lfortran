module allocate_derived_type_spec_01_m
    implicit none
    type :: base
        integer :: x = 1
    end type
    type, extends(base) :: ext
        integer :: y = 2
    end type
end module

program allocate_derived_type_spec_01
    use allocate_derived_type_spec_01_m
    implicit none
    class(base), allocatable :: b
    allocate(ext :: b)
    if (b%x /= 1) error stop
    print '(I0)', b%x
end program
