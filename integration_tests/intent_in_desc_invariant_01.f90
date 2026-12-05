! Test that INTENT(IN) DescriptorArray metadata loads marked !invariant.load
! under --fast work correctly across external subroutine calls, and that
! INTENT(INOUT) and local arrays remain safe when descriptors are modified.
module intent_in_desc_invariant_01_mod
    implicit none

    type :: container_t
        integer, allocatable :: alloc_arr(:)
        integer, pointer :: ptr_arr(:) => null()
    end type

    type :: outer_t
        type(container_t) :: inner
        type(container_t), pointer :: ptr_inner => null()
    end type

contains

    subroutine accum_external(val, acc)
        integer, intent(in) :: val
        integer, intent(inout) :: acc
        acc = acc + val
    end subroutine

    subroutine sum_intent_in_assumed_shape(a, res)
        integer, intent(in) :: a(:)
        integer, intent(out) :: res
        integer :: i
        res = 0
        do i = 1, size(a)
            call accum_external(a(i), res)
        end do
    end subroutine

    subroutine sum_intent_in_alloc(a, res)
        integer, allocatable, intent(in) :: a(:)
        integer, intent(out) :: res
        integer :: i
        res = 0
        do i = 1, size(a)
            call accum_external(a(i), res)
        end do
    end subroutine

    subroutine sum_intent_in_ptr(a, res)
        integer, pointer, intent(in) :: a(:)
        integer, intent(out) :: res
        integer :: i
        res = 0
        do i = 1, size(a)
            call accum_external(a(i), res)
        end do
    end subroutine

    subroutine sum_intent_in_2d(a, res)
        integer, intent(in) :: a(:, :)
        integer, intent(out) :: res
        integer :: i, j
        res = 0
        do j = 1, size(a, 2)
            do i = 1, size(a, 1)
                call accum_external(a(i, j), res)
            end do
        end do
    end subroutine

    subroutine sum_intent_in_derived(c, res)
        type(container_t), intent(in) :: c
        integer, intent(out) :: res
        integer :: i
        res = 0
        do i = 1, size(c%alloc_arr)
            call accum_external(c%alloc_arr(i), res)
        end do
        do i = 1, size(c%ptr_arr)
            call accum_external(c%ptr_arr(i), res)
        end do
    end subroutine

    subroutine sum_intent_in_nested(o, res)
        type(outer_t), intent(in) :: o
        integer, intent(out) :: res
        integer :: i
        res = 0
        do i = 1, size(o%inner%alloc_arr)
            call accum_external(o%inner%alloc_arr(i), res)
        end do
        do i = 1, size(o%inner%ptr_arr)
            call accum_external(o%inner%ptr_arr(i), res)
        end do
    end subroutine

    subroutine sum_intent_in_ptr_intermediate(o, res)
        type(outer_t), intent(in) :: o
        integer, intent(out) :: res
        integer :: i
        res = 0
        do i = 1, size(o%ptr_inner%alloc_arr)
            call accum_external(o%ptr_inner%alloc_arr(i), res)
        end do
    end subroutine

    subroutine mutate_inout_arr(a, res)
        integer, allocatable, intent(inout) :: a(:)
        integer, intent(out) :: res
        integer :: i
        res = 0
        do i = 1, size(a)
            call accum_external(a(i), res)
        end do
    end subroutine

    subroutine sum_local_arr(n, res)
        integer, intent(in) :: n
        integer, intent(out) :: res
        integer, allocatable :: local_a(:)
        integer :: i
        allocate(local_a(n))
        do i = 1, n
            local_a(i) = i * 2
        end do
        res = 0
        do i = 1, n
            call accum_external(local_a(i), res)
        end do
    end subroutine

end module

program intent_in_desc_invariant_01
    use intent_in_desc_invariant_01_mod
    implicit none

    integer, allocatable :: a1(:), a2(:, :)
    integer, target :: tgt(5)
    integer, pointer :: p1(:) => null()
    type(container_t), target :: c
    type(outer_t) :: o
    integer :: res, i, j

    allocate(a1(6))
    do i = 1, 6
        a1(i) = i
    end do
    call sum_intent_in_assumed_shape(a1, res)
    if (res /= 21) error stop 1

    ! Strided slice of assumed-shape array
    call sum_intent_in_assumed_shape(a1(1:6:2), res)
    if (res /= 9) error stop 2

    call sum_intent_in_alloc(a1, res)
    if (res /= 21) error stop 9

    tgt = [1, 2, 3, 4, 5]
    p1 => tgt(1:5:2)
    call sum_intent_in_ptr(p1, res)
    if (res /= 9) error stop 10

    allocate(a2(3, 4))
    do j = 1, 4
        do i = 1, 3
            a2(i, j) = i + 10 * j
        end do
    end do
    call sum_intent_in_2d(a2, res)
    if (res /= 324) error stop 3

    allocate(c%alloc_arr(4))
    c%alloc_arr = [10, 20, 30, 40]
    tgt = [1, 2, 3, 4, 5]
    c%ptr_arr => tgt
    call sum_intent_in_derived(c, res)
    if (res /= 115) error stop 4

    allocate(o%inner%alloc_arr(3))
    o%inner%alloc_arr = [5, 10, 15]
    o%inner%ptr_arr => tgt(2:5)
    call sum_intent_in_nested(o, res)
    if (res /= 44) error stop 5

    o%ptr_inner => c
    call sum_intent_in_ptr_intermediate(o, res)
    if (res /= 100) error stop 6

    call mutate_inout_arr(a1, res)
    if (res /= 21) error stop 7

    call sum_local_arr(5, res)
    if (res /= 30) error stop 8

    print *, "ok"
end program
