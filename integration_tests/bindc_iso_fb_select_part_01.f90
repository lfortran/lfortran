program bindc_iso_fb_select_part_01
! CFI_select_part (F2023 18.5.5.8) sets the elem_len member of the result
! to the element size of its type; the elem_len argument is used only for
! a character type and is otherwise ignored (here it is passed as 0).
use iso_c_binding, only: c_int, c_double, c_char
implicit none

type, bind(c) :: rec_t
    real(c_double) :: x
    integer(c_int) :: i
    character(kind=c_char) :: s(3)
end type

interface
    integer(c_int) function select_int_part(a) bind(c)
    import :: c_int, rec_t
    type(rec_t), intent(in) :: a(:)
    end function

    integer(c_int) function select_double_part(a) bind(c)
    import :: c_int, rec_t
    type(rec_t), intent(in) :: a(:)
    end function

    integer(c_int) function select_char_part(a) bind(c)
    import :: c_int, rec_t
    type(rec_t), intent(in) :: a(:)
    end function
end interface

type(rec_t) :: recs(3)

recs(1) = rec_t(1.5_c_double, 8, ['a', 'b', 'c'])
recs(2) = rec_t(2.5_c_double, 9, ['d', 'e', 'f'])
recs(3) = rec_t(3.5_c_double, 10, ['g', 'h', 'i'])

if (select_int_part(recs) /= 0) error stop "int part"
if (select_double_part(recs) /= 0) error stop "double part"
if (select_char_part(recs) /= 0) error stop "char part"
print *, "ok"
end program
