module global_struct_setup_01_m
type :: t
    character(3) :: s = 'abc'
end type
type(t) :: x(2)
integer :: a(300) = 1
end module
