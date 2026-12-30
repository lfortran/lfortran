! Module compiled separately whose runtime-initialized globals (large
! scalar-broadcast arrays) must be initialized even when the main program does
! not `use` this module.
module global_init_09_m
    implicit none

    integer :: ai(257) = 1
    real(4) :: ar4(300) = 2.5
    real(8) :: ar8(512) = 1.5d0
    logical :: al(257) = .true.
    complex(8) :: ac(257) = (1.5d0, -2.5d0)
    character(len=4) :: as(257) = "abcd"
end module global_init_09_m
