module protected_02_other_m
    implicit none
    integer :: ext_v = 1
end module protected_02_other_m

module protected_02_m
    use protected_02_other_m, only: ext_v
    implicit none
    integer :: a = 1
    protected :: a
    protected c
    integer :: c = 3

    protected
    protected :: ext_v
    integer, parameter :: p1 = 1
    protected :: p1
    protected :: p2
    integer, parameter :: p2 = 2
    integer :: p3
    protected :: p3
    parameter (p3 = 3)
    integer :: cmn_v
    protected :: cmn_v
    common /blk1/ cmn_v
    protected :: undecl_v
    type :: t_not_var
        integer :: x
    end type t_not_var
    protected :: t_not_var
contains
    subroutine sub(arg)
        integer :: arg
        protected :: arg
    end subroutine sub
end module protected_02_m

program protected_02
    use protected_02_m, only: a, c
    implicit none
    integer :: local_v = 1
    protected :: local_v
    a = 10
    c = 20
end program protected_02
