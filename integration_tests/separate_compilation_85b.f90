module separate_compilation_85b
    use separate_compilation_85a, only: t_a
    implicit none

    type, extends(t_a) :: t_b
        integer :: bval = 20
        integer, allocatable :: y(:)
    end type

end module
