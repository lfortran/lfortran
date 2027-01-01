! An ASYNCHRONOUS variable can be read and changed by calls that follow the
! call it was an actual argument of (F2018 18.10.4), as with MPI persistent
! requests. With --fast the stores to `x` were removed and `y` was never read
! again, because the dummy arguments are not ASYNCHRONOUS.
module asynchronous_04_procedures
use asynchronous_04_module, only: send_init => async04_send_init, &
    receive_init => async04_receive_init, transfer_data => async04_transfer
implicit none
private
public :: local_arrays, allocatables, components, sections, dummies, &
    host_variables, attribute_in_internal, attribute_in_block, &
    associate_names, associate_init, pointers, pointer_targets, &
    equivalenced, buffers

type :: buffers
    integer :: before
    integer :: send(3)
    integer :: receive(3)
end type

contains

    integer function local_arrays() result(total)
    integer, asynchronous :: x(3), y(3)
    integer :: i
    call send_init(x, 3)
    call receive_init(y, 3)
    total = 0
    do i = 1, 3
        x = i
        y = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    end function

    integer function allocatables() result(total)
    integer, allocatable, asynchronous :: x(:), y(:)
    integer :: i
    allocate(x(3), y(3))
    call send_init(x, 3)
    call receive_init(y, 3)
    total = 0
    do i = 1, 3
        x(:) = i
        y(:) = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    end function

    integer function components() result(total)
    type(buffers), asynchronous :: b
    integer :: i
    b%before = 5
    call send_init(b%send, 3)
    call receive_init(b%receive, 3)
    total = 0
    do i = 1, 3
        b%send = i
        b%receive = 0
        call transfer_data()
        total = total + b%receive(1) + b%receive(2) + b%receive(3)
    end do
    if (b%before /= 5) error stop
    end function

    integer function sections() result(total)
    integer, asynchronous :: a(3,2)
    integer :: i
    call send_init(a(:,1), 3)
    call receive_init(a(:,2), 3)
    total = 0
    do i = 1, 3
        a(:,1) = i
        a(:,2) = 0
        call transfer_data()
        total = total + a(1,2) + a(2,2) + a(3,2)
    end do
    end function

    subroutine dummies(x, y, total)
    integer, intent(inout), asynchronous :: x(3), y(3)
    integer, intent(out) :: total
    integer :: i
    call send_init(x, 3)
    call receive_init(y, 3)
    total = 0
    do i = 1, 3
        x = i
        y = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    end subroutine

    integer function host_variables() result(total)
    integer, asynchronous :: x(3), y(3)
    integer :: i
    call init()
    total = 0
    do i = 1, 3
        x = i
        y = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    contains
        subroutine init()
        call send_init(x, 3)
        call receive_init(y, 3)
        end subroutine
    end function

    integer function attribute_in_internal() result(total)
    integer :: x(3), y(3)
    integer :: i
    call init()
    total = 0
    do i = 1, 3
        x = i
        y = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    contains
        subroutine init()
        asynchronous :: x, y
        call send_init(x, 3)
        call receive_init(y, 3)
        end subroutine
    end function

    integer function attribute_in_block() result(total)
    integer :: x(3), y(3)
    integer :: i
    block
        asynchronous :: x, y
        call send_init(x, 3)
        call receive_init(y, 3)
        total = 0
        do i = 1, 3
            x = i
            y = 0
            call transfer_data()
            total = total + y(1) + y(2) + y(3)
        end do
    end block
    end function

    integer function associate_names() result(total)
    integer, asynchronous :: x(3), y(3)
    integer :: i
    associate (p => x, q => y)
        call send_init(p, 3)
        call receive_init(q, 3)
        total = 0
        do i = 1, 3
            p = i
            q = 0
            call transfer_data()
            total = total + q(1) + q(2) + q(3)
        end do
    end associate
    end function

    integer function associate_init() result(total)
    integer, asynchronous :: x(3), y(3)
    integer :: i
    associate (p => x, q => y(:))
        call send_init(p, 3)
        call receive_init(q, 3)
    end associate
    total = 0
    do i = 1, 3
        x = i
        y = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    end function

    integer function pointers() result(total)
    integer, pointer, asynchronous :: x(:), y(:)
    integer :: i
    allocate(x(3), y(3))
    call send_init(x, 3)
    call receive_init(y, 3)
    total = 0
    do i = 1, 3
        x(:) = i
        y(:) = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    deallocate(x, y)
    end function

    integer function pointer_targets() result(total)
    integer, target, asynchronous :: x(3), y(3)
    integer, pointer, asynchronous :: p(:), q(:)
    integer :: i
    p => x
    q => y
    call send_init(p, 3)
    call receive_init(q, 3)
    total = 0
    do i = 1, 3
        x = i
        y = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    end function

    integer function equivalenced() result(total)
    integer, asynchronous :: x(3), y(3)
    integer :: x2(3), y2(3)
    equivalence (x, x2), (y, y2)
    integer :: i
    call send_init(x, 3)
    call receive_init(y, 3)
    total = 0
    do i = 1, 3
        x = i
        y = 0
        call transfer_data()
        total = total + y(1) + y(2) + y(3)
    end do
    end function

end module

program asynchronous_04
use asynchronous_04_procedures
implicit none
integer :: x(3), y(3), total

if (local_arrays() /= 18) error stop
if (allocatables() /= 18) error stop
if (components() /= 18) error stop
if (sections() /= 18) error stop
call dummies(x, y, total)
if (total /= 18) error stop
if (host_variables() /= 18) error stop
if (attribute_in_internal() /= 18) error stop
if (attribute_in_block() /= 18) error stop
if (associate_names() /= 18) error stop
if (associate_init() /= 18) error stop
if (pointers() /= 18) error stop
if (pointer_targets() /= 18) error stop
if (equivalenced() /= 18) error stop

end program
