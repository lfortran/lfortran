module bindc_iso_fb_lbound_zero_01_mod
! F2018 18.5.3 p3: A C descriptor for a nonallocatable nonpointer bind(C)
! dummy has attribute == CFI_attribute_other and dim[i].lower_bound == 0,
! while allocatable and pointer bind(C) dummies preserve their lower bounds.
! Inside a Fortran bind(C) procedure, nonallocatable nonpointer assumed-shape
! and assumed-rank dummies still have Fortran lower bound 1 (or their
! explicit lower bound).
use iso_c_binding, only: c_int, c_int32_t, c_char
implicit none

interface
    integer(c_int) function clbz01_check_shape_1d(d, ext, first, last) bind(C)
        import :: c_int, c_int32_t
        integer(c_int32_t), intent(in) :: d(:)
        integer(c_int32_t), value :: ext, first, last
    end function

    integer(c_int) function clbz01_check_rank_1d(d, ext, first, last) bind(C)
        import :: c_int, c_int32_t
        integer(c_int32_t), intent(in) :: d(..)
        integer(c_int32_t), value :: ext, first, last
    end function

    integer(c_int) function clbz01_check_typestar_1d(d, ext, first, last) bind(C)
        import :: c_int, c_int32_t
        type(*), intent(in) :: d(..)
        integer(c_int32_t), value :: ext, first, last
    end function

    integer(c_int) function clbz01_check_shape_2d(d, ext0, ext1, v00, v20, v12) bind(C)
        import :: c_int, c_int32_t
        integer(c_int32_t), intent(in) :: d(:, :)
        integer(c_int32_t), value :: ext0, ext1, v00, v20, v12
    end function

    integer(c_int) function clbz01_check_rank_2d(d, ext0, ext1, v00, v20, v12) bind(C)
        import :: c_int, c_int32_t
        integer(c_int32_t), intent(in) :: d(..)
        integer(c_int32_t), value :: ext0, ext1, v00, v20, v12
    end function

    integer(c_int) function clbz01_check_char_shape(d, ext) bind(C)
        import :: c_int, c_int32_t, c_char
        character(kind=c_char, len=*), intent(in) :: d(:)
        integer(c_int32_t), value :: ext
    end function

    integer(c_int) function clbz01_check_char_rank(d, ext) bind(C)
        import :: c_int, c_int32_t, c_char
        character(kind=c_char, len=*), intent(in) :: d(..)
        integer(c_int32_t), value :: ext
    end function

    integer(c_int) function clbz01_check_alloc_shape(d, lb, ext, first, last) bind(C)
        import :: c_int, c_int32_t
        integer(c_int32_t), allocatable, intent(in) :: d(:)
        integer(c_int32_t), value :: lb, ext, first, last
    end function

    integer(c_int) function clbz01_check_alloc_rank(d, lb, ext, first, last) bind(C)
        import :: c_int, c_int32_t
        integer(c_int32_t), allocatable, intent(in) :: d(..)
        integer(c_int32_t), value :: lb, ext, first, last
    end function

    integer(c_int) function clbz01_check_ptr_shape(d, lb, ext, first, last) bind(C)
        import :: c_int, c_int32_t
        integer(c_int32_t), pointer, intent(in) :: d(:)
        integer(c_int32_t), value :: lb, ext, first, last
    end function

    integer(c_int) function clbz01_check_ptr_rank(d, lb, ext, first, last) bind(C)
        import :: c_int, c_int32_t
        integer(c_int32_t), pointer, intent(in) :: d(..)
        integer(c_int32_t), value :: lb, ext, first, last
    end function

    integer(c_int) function clbz01_call_fortran_rank() bind(C)
        import :: c_int
    end function
end interface

contains

    integer(c_int) function flbz01_check_shape(d, first, last) bind(C)
        integer(c_int32_t), intent(in) :: d(:)
        integer(c_int32_t), value :: first, last
        flbz01_check_shape = 0
        if (lbound(d, 1) /= 1) flbz01_check_shape = 1
        if (ubound(d, 1) /= size(d)) flbz01_check_shape = 2
        if (d(1) /= first .or. d(size(d)) /= last) flbz01_check_shape = 3
    end function

    integer(c_int) function flbz01_check_rank(d, first, last) bind(C, name="flbz01_check_rank_from_c")
        integer(c_int32_t), intent(in) :: d(..)
        integer(c_int32_t), value :: first, last
        flbz01_check_rank = 0
        select rank (d)
        rank (1)
            if (lbound(d, 1) /= 1) flbz01_check_rank = 1
            if (ubound(d, 1) /= size(d)) flbz01_check_rank = 2
            if (d(1) /= first .or. d(size(d)) /= last) flbz01_check_rank = 3
        rank (2)
            if (lbound(d, 1) /= 1 .or. lbound(d, 2) /= 1) flbz01_check_rank = 4
            if (d(1, 1) /= first .or. d(size(d, 1), size(d, 2)) /= last) flbz01_check_rank = 5
        rank default
            flbz01_check_rank = 6
        end select
    end function

    integer(c_int) function flbz01_check_alloc(d, lb, first, last) bind(C)
        integer(c_int32_t), allocatable, intent(in) :: d(:)
        integer(c_int32_t), value :: lb, first, last
        flbz01_check_alloc = 0
        if (lbound(d, 1) /= lb) flbz01_check_alloc = 1
        if (d(lb) /= first .or. d(lb + size(d) - 1) /= last) flbz01_check_alloc = 2
    end function

    subroutine fwd_to_c(d, ext, first, last)
        integer(c_int32_t), intent(in) :: d(..)
        integer(c_int32_t), value :: ext, first, last
        if (clbz01_check_rank_1d(d, ext, first, last) /= 0) error stop 90
    end subroutine

end module

program bindc_iso_fb_lbound_zero_01
use iso_c_binding, only: c_int32_t, c_char
use bindc_iso_fb_lbound_zero_01_mod
implicit none

integer(c_int32_t) :: a(4)
integer(c_int32_t), target :: b(2:5)
integer(c_int32_t) :: m(2:4, -1:1)
integer(c_int32_t), allocatable :: al(:)
integer(c_int32_t), pointer :: p(:), p2(:)
character(kind=c_char, len=2) :: ch(3:5)
integer :: i, j

a = [10, 20, 30, 40]
b = [11, 22, 33, 44]
do j = -1, 1
    do i = 2, 4
        m(i, j) = i * 10 + (j + 2)
    end do
end do
allocate(al(3:6))
al = [31, 32, 33, 34]
p => b
allocate(p2(-3:0))
p2 = [71, 72, 73, 74]
ch = ["ab", "cd", "ef"]

! Nonallocatable nonpointer assumed-shape and assumed-rank dummies:
! lower_bound must be 0 regardless of actual argument's lower bounds or kind.
if (clbz01_check_shape_1d(a, 4, 10, 40) /= 0) error stop 1
if (clbz01_check_rank_1d(a, 4, 10, 40) /= 0) error stop 2
if (clbz01_check_shape_1d(b, 4, 11, 44) /= 0) error stop 3
if (clbz01_check_rank_1d(b, 4, 11, 44) /= 0) error stop 4
if (clbz01_check_typestar_1d(b, 4, 11, 44) /= 0) error stop 5

! 2D explicit non-1 lower bounds
if (clbz01_check_shape_2d(m, 3, 3, m(2, -1), m(4, -1), m(3, 1)) /= 0) error stop 6
if (clbz01_check_rank_2d(m, 3, 3, m(2, -1), m(4, -1), m(3, 1)) /= 0) error stop 7

! Allocatable and pointer actuals passed to nonallocatable nonpointer dummies
if (clbz01_check_shape_1d(al, 4, 31, 34) /= 0) error stop 8
if (clbz01_check_rank_1d(al, 4, 31, 34) /= 0) error stop 9
if (clbz01_check_shape_1d(p, 4, 11, 44) /= 0) error stop 10
if (clbz01_check_rank_1d(p, 4, 11, 44) /= 0) error stop 11
if (clbz01_check_shape_1d(p2, 4, 71, 74) /= 0) error stop 12
if (clbz01_check_rank_1d(p2, 4, 71, 74) /= 0) error stop 13

! Array sections (contiguous and strided)
if (clbz01_check_shape_1d(a(1:4:2), 2, 10, 30) /= 0) error stop 14
if (clbz01_check_rank_1d(a(1:4:2), 2, 10, 30) /= 0) error stop 15
if (clbz01_check_shape_1d(b(3:5:2), 2, 22, 44) /= 0) error stop 16
if (clbz01_check_rank_1d(b(3:5:2), 2, 22, 44) /= 0) error stop 17

! Character array with non-1 lower bound
if (clbz01_check_char_shape(ch, 3) /= 0) error stop 18
if (clbz01_check_char_rank(ch, 3) /= 0) error stop 19

! Forwarded assumed-rank dummy
call fwd_to_c(b, 4, 11, 44)
call fwd_to_c(al, 4, 31, 34)

! Allocatable and pointer dummies MUST preserve their lower bounds and attribute
if (clbz01_check_alloc_shape(al, 3, 4, 31, 34) /= 0) error stop 20
if (clbz01_check_alloc_rank(al, 3, 4, 31, 34) /= 0) error stop 21
if (clbz01_check_ptr_shape(p, 2, 4, 11, 44) /= 0) error stop 22
if (clbz01_check_ptr_rank(p, 2, 4, 11, 44) /= 0) error stop 23
if (clbz01_check_ptr_shape(p2, -3, 4, 71, 74) /= 0) error stop 24
if (clbz01_check_ptr_rank(p2, -3, 4, 71, 74) /= 0) error stop 25

! Fortran-defined bind(C) procedures still see Fortran lower bound 1 for
! nonallocatable nonpointer dummies, and preserved bounds for allocatable ones.
if (flbz01_check_shape(b, 11, 44) /= 0) error stop 26
if (flbz01_check_rank(b, 11, 44) /= 0) error stop 27
if (flbz01_check_rank(m, m(2, -1), m(4, 1)) /= 0) error stop 28
if (flbz01_check_alloc(al, 3, 31, 34) /= 0) error stop 29
if (clbz01_call_fortran_rank() /= 0) error stop 30

deallocate(p2)
print *, "ok"
end program
