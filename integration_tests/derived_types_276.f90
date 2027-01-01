module derived_types_276_mod
    implicit none

    type :: bitfield
        integer :: chunk(0:1) = 0
        real :: mat(0:1, 1:2) = 0.0
        character(len=4) :: tags(2) = 'init'
    end type

    type :: outer_t
        type(bitfield) :: inner(2)
        type(bitfield) :: nest
    end type

    type :: holder_t
        type(bitfield), allocatable :: items(:)
    end type

    type :: cell_avg
        real :: rho = 0.0
        real :: vc(3) = 0.0
    end type

    type :: mapper_t
        integer :: bias = 0
    contains
        procedure, private :: gather_1
        procedure, private :: gather_2
        generic :: gather_offp => gather_1, gather_2
    end type

    interface scatter
        module procedure scatter_int
    end interface

    type(cell_avg), allocatable, target :: zone(:)

contains

    subroutine scatter_int(a, b)
        integer, intent(in) :: a(:)
        integer, intent(out) :: b(:)
        b = a + 1
    end subroutine

    subroutine sub_inout(x)
        integer, intent(inout) :: x(:)
        x = x * 2
    end subroutine

    subroutine sub_no_intent(x, n)
        integer, intent(in) :: n
        integer :: x(n)
        x = x + 10
    end subroutine

    subroutine sub_fixed(x)
        integer, intent(inout) :: x(3)
        x = x + 5
    end subroutine

    elemental subroutine sub_elem_value(x)
        integer, value :: x
        x = -999
    end subroutine

    elemental subroutine sub_elem_inout(x)
        integer, intent(inout) :: x
        x = x + 1
    end subroutine

    subroutine sub_target(x, n)
        integer, intent(in) :: n
        integer, target :: x(n)
        x = x + 3
    end subroutine

    subroutine sub_contiguous(x)
        integer, intent(inout), contiguous :: x(:)
        x = x + 7
    end subroutine

    subroutine sub_optional(x)
        integer, intent(inout), optional :: x(:)
        if (present(x)) x = x + 1
    end subroutine

    subroutine sub_2d(x)
        integer, intent(inout) :: x(:, :)
        x = x * 3
    end subroutine

    subroutine sub_real_out(arr)
        real, intent(out) :: arr(:)
        integer :: i
        do i = 1, size(arr)
            arr(i) = real(i * 10)
        end do
    end subroutine

    subroutine sub_real_inout(arr)
        real, intent(inout) :: arr(:)
        arr = arr + 1.5
    end subroutine

    subroutine sub_char_inout(s)
        character(len=4), intent(inout) :: s(:)
        s = 'done'
    end subroutine

    subroutine sub_idx_expr(x, delta)
        integer, intent(inout) :: x(:)
        integer, intent(in) :: delta
        x = x + delta
    end subroutine

    subroutine gather_1(this, local_data)
        class(mapper_t), intent(in) :: this
        integer, intent(inout) :: local_data(:)
        local_data = local_data + this%bias
    end subroutine

    subroutine gather_2(this, onp_data, offp_data)
        class(mapper_t), intent(in) :: this
        integer, intent(in) :: onp_data(:)
        integer, intent(out) :: offp_data(:)
        offp_data = onp_data + this%bias
    end subroutine

    integer function sum_in_fn(x) result(res)
        integer, intent(in) :: x(:)
        res = sum(x)
    end function

    integer function bump_and_sum(x) result(res)
        integer, intent(inout) :: x(:)
        x = x + 2
        res = sum(x)
    end function

    subroutine test_bf_assumed(vin, vout, mapper)
        type(bitfield), intent(in) :: vin(:)
        type(bitfield), intent(out) :: vout(:)
        type(mapper_t), intent(in) :: mapper
        integer :: n
        do n = 0, 1
            call scatter(vin%chunk(n), vout%chunk(n))
            call sub_inout(vout%chunk(n))
        end do
        do n = 0, 1
            call mapper%gather_offp(vout%chunk(n))
        end do
    end subroutine

    subroutine test_bf_explicit(arr, n)
        integer, intent(in) :: n
        type(bitfield), intent(inout) :: arr(n)
        call sub_no_intent(arr%chunk(0), n)
    end subroutine

    subroutine test_zone()
        integer :: n
        allocate(zone(4))
        call sub_real_out(zone%rho)
        do n = 1, 3
            call sub_real_out(zone%vc(n))
        end do
    end subroutine

end module derived_types_276_mod

program derived_types_276
    use derived_types_276_mod
    implicit none

    type(bitfield), parameter :: p_bf(3) = [ &
        bitfield([1, 2], reshape([0.0, 0.0, 0.0, 0.0], [2, 2]), ['aaaa', 'bbbb']), &
        bitfield([3, 4], reshape([0.0, 0.0, 0.0, 0.0], [2, 2]), ['cccc', 'dddd']), &
        bitfield([5, 6], reshape([0.0, 0.0, 0.0, 0.0], [2, 2]), ['eeee', 'ffff']) ]

    type(bitfield) :: a(3), b(3), c(3)
    type(bitfield) :: grid(2, 3)
    type(outer_t) :: out_arr(3)
    type(holder_t) :: holder
    type(mapper_t) :: mapper
    type(cell_avg), pointer :: zp(:)
    integer :: i, j, k, s

    mapper%bias = 5

    ! 1. Assumed-shape struct array, non-default lower bound chunk(0:1),
    !    generic interface, intent(in)/intent(out)/intent(inout), type-bound generic
    a(1)%chunk = [1, 10]
    a(2)%chunk = [2, 20]
    a(3)%chunk = [3, 30]
    call test_bf_assumed(a, b, mapper)
    ! chunk(0): (a+1)*2 + 5 = [9, 11, 13]
    ! chunk(1): (a+1)*2 + 5 = [27, 47, 67]
    if (any(b%chunk(0) /= [9, 11, 13])) error stop 1
    if (any(b%chunk(1) /= [27, 47, 67])) error stop 2
    if (any(a%chunk(0) /= [1, 2, 3])) error stop 3
    if (any(a%chunk(1) /= [10, 20, 30])) error stop 4

    ! 2. Two-argument type-bound generic procedure
    do k = 0, 1
        call mapper%gather_offp(a%chunk(k), c%chunk(k))
    end do
    if (any(c%chunk(0) /= [6, 7, 8])) error stop 5
    if (any(c%chunk(1) /= [15, 25, 35])) error stop 6

    ! 3. Fixed-size, explicit-shape, no-intent, value, target, contiguous, optional
    call sub_fixed(a%chunk(0))
    if (any(a%chunk(0) /= [6, 7, 8])) error stop 7
    if (any(a%chunk(1) /= [10, 20, 30])) error stop 8

    call test_bf_explicit(a, 3)
    if (any(a%chunk(0) /= [16, 17, 18])) error stop 9
    if (any(a%chunk(1) /= [10, 20, 30])) error stop 10

    call sub_elem_value(a%chunk(0))
    if (any(a%chunk(0) /= [16, 17, 18])) error stop 11
    call sub_elem_inout(a%chunk(0))
    if (any(a%chunk(0) /= [17, 18, 19])) error stop 111
    a%chunk(0) = [16, 17, 18]

    call sub_target(a%chunk(1), 3)
    if (any(a%chunk(1) /= [13, 23, 33])) error stop 12

    call sub_contiguous(a%chunk(0))
    if (any(a%chunk(0) /= [23, 24, 25])) error stop 13

    call sub_optional(a%chunk(0))
    if (any(a%chunk(0) /= [24, 25, 26])) error stop 14
    call sub_optional()

    ! 4. Functions: intent(in) and intent(inout)
    s = sum_in_fn(a%chunk(0))
    if (s /= 75) error stop 15
    s = bump_and_sum(a%chunk(1))
    if (s /= 75) error stop 16
    if (any(a%chunk(1) /= [15, 25, 35])) error stop 17

    ! 5. Non-trivial expression subscript
    k = 1
    call sub_idx_expr(a%chunk(k - 1), 100)
    if (any(a%chunk(0) /= [124, 125, 126])) error stop 19
    if (any(a%chunk(1) /= [15, 25, 35])) error stop 20

    ! 6. Module allocatable, target array (Truchas zone_module pattern) and pointer
    call test_zone()
    if (any(abs(zone%rho - [10.0, 20.0, 30.0, 40.0]) > 1e-6)) error stop 21
    do k = 1, 3
        if (any(abs(zone%vc(k) - [10.0, 20.0, 30.0, 40.0]) > 1e-6)) error stop 22
    end do
    zp => zone
    call sub_real_inout(zp%vc(2))
    if (any(abs(zone%vc(2) - [11.5, 21.5, 31.5, 41.5]) > 1e-6)) error stop 23
    if (any(abs(zone%vc(1) - [10.0, 20.0, 30.0, 40.0]) > 1e-6)) error stop 24
    if (any(abs(zone%vc(3) - [10.0, 20.0, 30.0, 40.0]) > 1e-6)) error stop 25

    ! 7. Array section of struct array
    call sub_real_inout(zone(1:4:2)%vc(3))
    if (any(abs(zone%vc(3) - [11.5, 20.0, 31.5, 40.0]) > 1e-6)) error stop 26

    ! 8. 2D array of structs and 2D array component
    do j = 1, 3
        do i = 1, 2
            grid(i, j)%chunk = [i + 10 * j, -(i + 10 * j)]
        end do
    end do
    call sub_2d(grid%chunk(0))
    if (any(grid%chunk(0) /= reshape([33, 36, 63, 66, 93, 96], [2, 3]))) error stop 27
    if (any(grid%chunk(1) /= reshape([-11, -12, -21, -22, -31, -32], [2, 3]))) error stop 28
    call sub_inout(grid(2, :)%chunk(1))
    if (any(grid(2, :)%chunk(1) /= [-24, -44, -64])) error stop 29
    if (any(grid(1, :)%chunk(1) /= [-11, -21, -31])) error stop 30

    do i = 1, 3
        a(i)%mat(0, 1) = real(i)
        a(i)%mat(1, 2) = real(10 * i)
    end do
    call sub_real_inout(a%mat(1, 2))
    if (any(abs(a%mat(1, 2) - [11.5, 21.5, 31.5]) > 1e-6)) error stop 31
    if (any(abs(a%mat(0, 1) - [1.0, 2.0, 3.0]) > 1e-6)) error stop 32

    ! 9. Nested struct component & nested array component element
    do i = 1, 3
        out_arr(i)%nest%chunk = [i, 10 * i]
        out_arr(i)%inner(1)%chunk = [i, 2 * i]
        out_arr(i)%inner(2)%chunk = [10 * i, 20 * i]
    end do
    call sub_inout(out_arr%nest%chunk(1))
    if (any(out_arr%nest%chunk(1) /= [20, 40, 60])) error stop 33
    if (any(out_arr%nest%chunk(0) /= [1, 2, 3])) error stop 34
    call sub_inout(out_arr%inner(2)%chunk(0))
    if (any(out_arr%inner(2)%chunk(0) /= [20, 40, 60])) error stop 35
    if (any(out_arr%inner(1)%chunk(0) /= [1, 2, 3])) error stop 36
    call sub_inout(out_arr(1:3:2)%inner(2)%chunk(1))
    if (any(out_arr%inner(2)%chunk(1) /= [40, 40, 120])) error stop 37

    ! 10. Allocatable array component of a scalar struct
    allocate(holder%items(3))
    do i = 1, 3
        holder%items(i)%chunk = [i, 100 * i]
    end do
    call sub_inout(holder%items%chunk(1))
    if (any(holder%items%chunk(1) /= [200, 400, 600])) error stop 38
    if (any(holder%items%chunk(0) /= [1, 2, 3])) error stop 39

    ! 11. Character array component
    call sub_char_inout(a%tags(2))
    if (any(a%tags(2) /= 'done')) error stop 40
    if (any(a%tags(1) /= 'init')) error stop 41

    ! 12. Parameter array and vector-subscripted array passed to intent(in)
    if (sum_in_fn(p_bf%chunk(0)) /= 9) error stop 42
    if (sum_in_fn(p_bf%chunk(1)) /= 12) error stop 43
    if (sum_in_fn(c([3, 1])%chunk(1)) /= 50) error stop 44

    deallocate(zone)
    print *, "ok"
end program derived_types_276
