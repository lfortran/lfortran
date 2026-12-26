! The implied DO variable of a DATA statement in a module follows the
! implicit typing rules of the module.
module data_implicit_none
    implicit none
    integer :: a(3)
    data (a(i), i = 1, 3) /1, 2, 3/
end module

module data_implicit_real
    implicit real (i-n)
    integer :: b(3)
    data (b(j), j = 1, 3) /1, 2, 3/
end module
