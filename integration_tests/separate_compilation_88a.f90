module separate_compilation_88_types
implicit none
type :: run_t
    integer :: n = 0
end type run_t
type :: holder_t
    type(run_t) :: r
end type holder_t
end module separate_compilation_88_types
