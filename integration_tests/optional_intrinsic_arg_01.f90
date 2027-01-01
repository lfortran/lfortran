! An absent optional dummy argument passed on as an optional argument of an
! intrinsic function counts as absent there.
module optional_intrinsic_arg_01_mod
implicit none
contains
integer function find(string, substring, back)
    character(*), intent(in) :: string, substring
    logical, intent(in), optional :: back
    find = index(string, substring, back)
end function
integer function find_set(string, set, back)
    character(*), intent(in) :: string, set
    logical, intent(in), optional :: back
    find_set = scan(string, set, back)
end function
elemental integer function find_not(string, set, back)
    character(*), intent(in) :: string, set
    logical, intent(in), optional :: back
    find_not = verify(string, set, back)
end function
integer function rotate(i, shift, size)
    integer, intent(in) :: i, shift
    integer(8), intent(in), optional :: size
    rotate = ishftc(i, shift, size)
end function
complex function make_complex(x, y)
    real, intent(in) :: x
    real, intent(in), optional :: y
    make_complex = cmplx(x, y)
end function
complex function make_complex_i(x, y)
    integer, intent(in) :: x
    integer, intent(in), optional :: y
    make_complex_i = cmplx(x, y)
end function
integer function real_kind(p, r, radix)
    integer, intent(in), optional :: p, r, radix
    real_kind = selected_real_kind(p, r, radix)
end function
! Leaves nonzero values where the next call keeps its locals.
recursive integer function dirty_stack(n) result(r)
    integer, intent(in) :: n
    integer, volatile :: a(500)
    a = -1
    r = a(1)
    if (n > 0) r = dirty_stack(n - 1)
end function
end module

program optional_intrinsic_arg_01
use optional_intrinsic_arg_01_mod
implicit none
integer :: i
do i = 1, 3
    if (dirty_stack(2) /= -1) error stop
    if (find("abcabc", "b") /= 2) error stop
    if (dirty_stack(2) /= -1) error stop
    if (find_set("abcabc", "b") /= 2) error stop
    if (dirty_stack(2) /= -1) error stop
    if (find_not("abcabc", "b") /= 1) error stop
    if (dirty_stack(2) /= -1) error stop
    if (any(find_not(["abcabc", "bbcbbb"], "b") /= [1, 3])) error stop
    if (dirty_stack(2) /= -1) error stop
    if (rotate(1, 4) /= 16) error stop
    if (dirty_stack(2) /= -1) error stop
    if (make_complex(1.0) /= (1.0, 0.0)) error stop
    if (dirty_stack(2) /= -1) error stop
    if (make_complex_i(3) /= (3.0, 0.0)) error stop
    if (dirty_stack(2) /= -1) error stop
    if (real_kind(6) /= kind(1.0)) error stop
    if (dirty_stack(2) /= -1) error stop
    if (real_kind(r=300) /= kind(1.0d0)) error stop
end do
if (find("abcabc", "b", .false.) /= 2) error stop
if (find("abcabc", "b", .true.) /= 5) error stop
if (find_set("abcabc", "b", .false.) /= 2) error stop
if (find_set("abcabc", "b", .true.) /= 5) error stop
if (find_not("abcabc", "b", .false.) /= 1) error stop
if (find_not("abcabc", "b", .true.) /= 6) error stop
if (any(find_not(["abcabc", "bbcbbb"], "b", .true.) /= [6, 3])) error stop
if (rotate(1, 4, 8_8) /= 16) error stop
if (rotate(255, 4, 8_8) /= 255) error stop
if (rotate(int(z'F0'), 4, 8_8) /= 15) error stop
if (make_complex(1.0, 2.0) /= (1.0, 2.0)) error stop
if (make_complex_i(3, 4) /= (3.0, 4.0)) error stop
if (real_kind(6, 30, 2) /= kind(1.0)) error stop
print *, find("abcabc", "b"), rotate(1, 4), make_complex(1.0)
end program
