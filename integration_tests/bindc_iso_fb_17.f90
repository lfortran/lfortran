program bindc_iso_fb_17
! The version member of every C descriptor passed to a bind(c) procedure
! equals CFI_VERSION of the processor's ISO_Fortran_binding.h (F2023
! 18.5.3 p2): assumed-shape, assumed-rank, assumed-type, allocatable and
! pointer arrays and scalars, and assumed-length character dummies.
use iso_c_binding, only: c_int, c_char
implicit none

interface
    integer(c_int) function ver_int_shape(x) bind(c)
    import :: c_int
    integer(c_int), intent(in) :: x(:)
    end function

    integer(c_int) function ver_int_rank(x) bind(c)
    import :: c_int
    integer(c_int), intent(in) :: x(..)
    end function

    integer(c_int) function ver_type_star_rank(x) bind(c)
    import :: c_int
    type(*), intent(in) :: x(..)
    end function

    integer(c_int) function ver_int_allocatable(x) bind(c)
    import :: c_int
    integer(c_int), allocatable, intent(in) :: x(:)
    end function

    integer(c_int) function ver_int_pointer(x) bind(c)
    import :: c_int
    integer(c_int), pointer, intent(in) :: x(:)
    end function

    integer(c_int) function ver_scalar_allocatable(x) bind(c)
    import :: c_int
    integer(c_int), allocatable, intent(in) :: x
    end function

    integer(c_int) function ver_scalar_pointer(x) bind(c)
    import :: c_int
    integer(c_int), pointer, intent(in) :: x
    end function

    integer(c_int) function ver_char_scalar(x) bind(c)
    import :: c_int, c_char
    character(kind=c_char, len=*), intent(in) :: x
    end function

    integer(c_int) function ver_char_shape(x) bind(c)
    import :: c_int, c_char
    character(kind=c_char, len=*), intent(in) :: x(:)
    end function
end interface

integer(c_int) :: a(3) = [8, 9, 10]
integer(c_int), allocatable :: b(:), s
integer(c_int), pointer :: p(:), q
character(kind=c_char, len=4) :: c(2) = ["abcd", "efgh"]

allocate(b(2), s)
b = 1
s = 2
allocate(p(4), q)
p = 3
q = 4

if (ver_int_shape(a) /= 1) error stop "assumed-shape"
if (ver_int_rank(a) /= 1) error stop "assumed-rank"
if (ver_type_star_rank(a) /= 1) error stop "assumed-type"
if (ver_int_allocatable(b) /= 1) error stop "allocatable array"
if (ver_int_pointer(p) /= 1) error stop "pointer array"
if (ver_scalar_allocatable(s) /= 1) error stop "allocatable scalar"
if (ver_scalar_pointer(q) /= 1) error stop "pointer scalar"
if (ver_char_scalar("xyz") /= 1) error stop "character scalar"
if (ver_char_shape(c) /= 1) error stop "character array"
print *, "ok"

deallocate(b, s, p, q)
end program
