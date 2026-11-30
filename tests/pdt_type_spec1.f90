! Derived-type-specs with the type parameter values `*` and `:`, and
! by keyword, in type guards, ALLOCATE statements and array constructors
subroutine pdt_type_spec1(x, y, z)
type :: t(k, n)
    integer, kind :: k = 4
    integer, len :: n
end type
class(*), intent(in) :: x
type(t(4, *)), allocatable :: y, z(:)
type(t(4, 3)) :: w(2)
integer :: ierr
select type (x)
type is (t(4, *))
type is (t(n=*))
class is (t(k=8, n=*))
class is (t(*, *))
end select
allocate(t(4, *) :: y)
allocate(t(n=*) :: z(3), stat=ierr)
allocate(t(4, n=*) :: y, z(2))
allocate(t(:, :) :: y)
w = [t(4, 3) :: w(1), w(2)]
w = [t(k=4, n=3) :: w]
end subroutine
