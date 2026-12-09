! Names in PUBLIC and PRIVATE statements that are entities of the module:
! later procedures, generics, operators, assignment, USE-associated and
! renamed names, a submodule procedure, types, constants, a namelist group,
! an abstract interface, a procedure pointer, enumerators, an interface body
! and an intrinsic procedure, also re-exported through a USE.
module access_stmt_01_base
implicit none
private
public :: base_val, base_sub, base_t, base_gen, operator(.plus.)
integer :: base_val = 1
type :: base_t
    integer :: a = 0
end type
interface base_gen
    module procedure base_sub
end interface
interface operator(.plus.)
    module procedure plus_int
end interface
contains
subroutine base_sub(i)
    integer, intent(inout) :: i
    i = i + 1
end subroutine
integer function plus_int(a, b)
    integer, intent(in) :: a, b
    plus_int = a + b
end function
end module

module access_stmt_01_mod
use access_stmt_01_base
use iso_fortran_env, only: int64
implicit none
private
public :: later_sub, later_fun, gen, operator(+), assignment(=), operator(.minus.)
public :: my_t, cnt, pi, nml, smod_sub, abs_iface, pptr
public :: base_val, base_sub, base_t, base_gen, int64, operator(.plus.)
private :: hidden
integer :: cnt = 0, hidden = 2
real, parameter :: pi = 3.14
namelist /nml/ cnt
type :: my_t
    integer :: v = 0
end type
interface gen
    module procedure later_sub
end interface
interface operator(+)
    module procedure add_t
end interface
interface assignment(=)
    module procedure assign_t
end interface
interface operator(.minus.)
    module procedure minus_t
end interface
abstract interface
    subroutine abs_iface(i)
        integer, intent(inout) :: i
    end subroutine
end interface
procedure(abs_iface), pointer :: pptr => null()
interface
    module subroutine smod_sub(i)
        integer, intent(inout) :: i
    end subroutine
end interface
contains
subroutine later_sub(i)
    integer, intent(inout) :: i
    i = i + hidden
end subroutine
integer function later_fun()
    later_fun = 42
end function
type(my_t) function add_t(a, b)
    type(my_t), intent(in) :: a, b
    add_t%v = a%v + b%v
end function
type(my_t) function minus_t(a, b)
    type(my_t), intent(in) :: a, b
    minus_t%v = a%v - b%v
end function
subroutine assign_t(a, i)
    type(my_t), intent(out) :: a
    integer, intent(in) :: i
    a%v = i
end subroutine
end module

module access_stmt_01_extra
use access_stmt_01_base, only: renamed => base_val
use iso_c_binding, only: c_int
implicit none
private
public :: renamed, c_int, red, green, ext2, dt, write(formatted), cb_var
public :: sqrt, cos, cpu_time, dble
intrinsic :: sqrt, cpu_time, dble
real, intrinsic :: cos
enum, bind(c)
    enumerator :: red = 1, green
end enum
interface
    subroutine ext2()
    end subroutine
end interface
type :: dt
    integer :: v = 0
contains
    procedure :: wf
    generic :: write(formatted) => wf
end type
interface dt
    module procedure new_dt
end interface
integer :: cb_var
common /access_stmt_01_blk/ cb_var
contains
type(dt) function new_dt(i)
    integer, intent(in) :: i
    new_dt%v = i
end function
subroutine wf(dtv, unit, iotype, v_list, iostat, iomsg)
    class(dt), intent(in) :: dtv
    integer, intent(in) :: unit
    character(*), intent(in) :: iotype
    integer, intent(in) :: v_list(:)
    integer, intent(out) :: iostat
    character(*), intent(inout) :: iomsg
    write(unit, '(i0)', iostat=iostat, iomsg=iomsg) dtv%v
end subroutine
end module

module access_stmt_01_reexport
use access_stmt_01_extra
implicit none
private
public :: sqrt, cpu_time, dble
end module

submodule (access_stmt_01_mod) access_stmt_01_smod
contains
module procedure smod_sub
    i = i + 10
end procedure
end submodule

program access_stmt_01_main
use access_stmt_01_mod
use access_stmt_01_extra
use access_stmt_01_reexport
implicit none
type(my_t) :: a, b
integer :: i
type(dt) :: t
i = 0
call later_sub(i)
call gen(i)
call smod_sub(i)
call base_sub(i)
call base_gen(i)
if (i /= 16) error stop
a = 3
b = 4
a = a + b
if (a%v /= 7) error stop
a = a .minus. b
if (a%v /= 3) error stop
if ((1 .plus. 2) /= 3) error stop
if (later_fun() /= 42) error stop
if (base_val /= 1) error stop
if (cnt /= 0 .or. abs(pi - 3.14) > 1e-5 .or. int64 /= 8) error stop
pptr => later_sub
if (renamed /= 1 .or. red /= 1 .or. green /= 2 .or. c_int /= 4) error stop
t = dt(5)
if (t%v /= 5) error stop
if (abs(sqrt(4.0) - 2.0) > 1e-5) error stop
if (abs(dble(1) - 1.0d0) > 1e-12) error stop
print *, i, a%v
end program
