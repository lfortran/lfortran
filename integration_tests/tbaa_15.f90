! Pointer and allocatable array and derived-type struct slots (module globals,
! locals, and dummy arguments) carry descriptor TBAA metadata under --fast so
! LLVM can hoist descriptor loads out of loops while still respecting pointer
! aliasing and reassociation.
module tbaa_15_m
implicit none

type :: box_t
    real(8), pointer :: arr(:) => null()
    real(8) :: scale = 1.0d0
end type

type(box_t), pointer :: gbox => null()
real(8), target :: gbuf1(8), gbuf2(8)

contains

subroutine add_ptr_dummy(p, x, n)
    integer, intent(in) :: n
    real(8), pointer, intent(inout) :: p(:)
    real(8), intent(in) :: x(n)
    integer :: i
    do i = 1, n
        p(i) = p(i) + x(i)
    end do
end subroutine

subroutine add_alloc_dummy(a, x, n)
    integer, intent(in) :: n
    real(8), allocatable, intent(inout) :: a(:)
    real(8), intent(in) :: x(n)
    integer :: i
    do i = 1, n
        a(i) = a(i) + x(i)
    end do
end subroutine

subroutine add_struct_ptr_dummy(b, x, n)
    integer, intent(in) :: n
    type(box_t), pointer, intent(inout) :: b
    real(8), intent(in) :: x(n)
    integer :: i
    do i = 1, n
        b%arr(i) = b%arr(i) + b%scale * x(i)
    end do
end subroutine

subroutine add_local_ptr(tgt, x, n)
    integer, intent(in) :: n
    real(8), target, intent(inout) :: tgt(n)
    real(8), intent(in) :: x(n)
    real(8), pointer :: lp(:)
    integer :: i
    lp => tgt
    do i = 1, n
        lp(i) = lp(i) + x(i)
    end do
end subroutine

subroutine add_global_struct_ptr(x, n)
    integer, intent(in) :: n
    real(8), intent(in) :: x(n)
    integer :: i
    do i = 1, n
        gbox%arr(i) = gbox%arr(i) + gbox%scale * x(i)
    end do
end subroutine

subroutine switch_gbox_arr()
    gbox%arr => gbuf2
end subroutine

! A call inside the loop reassociates gbox%arr, so the descriptor must be
! reloaded after the call.
subroutine add_global_struct_reassoc(x, n)
    integer, intent(in) :: n
    real(8), intent(in) :: x(n)
    integer :: i
    do i = 1, n
        gbox%arr(i) = gbox%arr(i) + x(i)
        if (i == 4) call switch_gbox_arr()
    end do
end subroutine

end module

program tbaa_15
use tbaa_15_m
implicit none
integer, parameter :: n = 8
real(8), target :: buf(n)
real(8), pointer :: p(:)
real(8), allocatable :: a(:)
real(8) :: x(n)
type(box_t), target :: b_storage
type(box_t), pointer :: b
integer :: i

x = [(real(i, 8), i = 1, n)]

buf = 10.0d0
p => buf
call add_ptr_dummy(p, x, n)
if (any(abs(buf - (10.0d0 + x)) > 1.0d-12)) error stop 1

allocate(a(n))
a = 20.0d0
call add_alloc_dummy(a, x, n)
if (any(abs(a - (20.0d0 + x)) > 1.0d-12)) error stop 2

buf = 1.0d0
b_storage%arr => buf
b_storage%scale = 2.0d0
b => b_storage
call add_struct_ptr_dummy(b, x, n)
if (any(abs(buf - (1.0d0 + 2.0d0 * x)) > 1.0d-12)) error stop 3

buf = 5.0d0
call add_local_ptr(buf, x, n)
if (any(abs(buf - (5.0d0 + x)) > 1.0d-12)) error stop 4

gbuf1 = 3.0d0
b_storage%arr => gbuf1
b_storage%scale = 3.0d0
gbox => b_storage
call add_global_struct_ptr(x, n)
if (any(abs(gbuf1 - (3.0d0 + 3.0d0 * x)) > 1.0d-12)) error stop 5

gbuf1 = 0.0d0
gbuf2 = 100.0d0
b_storage%arr => gbuf1
gbox => b_storage
call add_global_struct_reassoc(x, n)
if (any(abs(gbuf1(1:4) - x(1:4)) > 1.0d-12)) error stop 6
if (any(abs(gbuf1(5:8)) > 1.0d-12)) error stop 7
if (any(abs(gbuf2(1:4) - 100.0d0) > 1.0d-12)) error stop 8
if (any(abs(gbuf2(5:8) - (100.0d0 + x(5:8))) > 1.0d-12)) error stop 9

deallocate(a)
print *, "ok"
end program
