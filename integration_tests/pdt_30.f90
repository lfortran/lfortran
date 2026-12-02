module pdt_30_m
implicit none
type :: t(k)
    integer, kind :: k
    real(k) :: x
end type
! Makes the specialization `t(4)` in this module.
type(t(4)) :: g
end module

program pdt_30
! A derived-type-spec `t(4)` in a main program, in a type guard or in the
! type-spec of an ALLOCATE statement, when the specialization of `t` it
! names was already made in the module that defines `t`.
use pdt_30_m, only: t, g
implicit none
class(*), allocatable :: p
allocate(t(4) :: p)
select type (p)
type is (t(4))
    p%x = 2.5
    if (p%x /= 2.5) error stop 1
    g = p
class default
    error stop 2
end select
if (g%x /= 2.5) error stop 3
print *, g%x
end program
