module file_unformatted_derived_type_array_02_types
    implicit none

    type :: meta_t
        integer :: tag = 0
        real(8) :: weight = 0.0d0
    end type meta_t

    type :: run_t
        integer :: first_step = 0
        type(meta_t) :: meta
    end type run_t

    type, extends(run_t) :: ext_run_t
        integer :: extra = 0
    end type ext_run_t

    type :: marker_t
        type(run_t), allocatable :: runs(:)
        type(run_t) :: fixed_runs(2)
    end type marker_t
end module file_unformatted_derived_type_array_02_types
