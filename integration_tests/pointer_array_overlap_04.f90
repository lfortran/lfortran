! Test array assignments whose RHS reads through a POINTER variable or
! POINTER derived-type component:
! - Non-TARGET LHS (local, dummy, or derived-type component) cannot be
!   aliased by a pointer (F2018 8.5.17, 10.2.2.3, 15.5.2.13(3)(b)),
!   unless the base expression of the pointer component itself reads LHS.
! - TARGET LHS (array or derived-type object) can be aliased by a pointer
!   or pointer component, so RHS must still be evaluated before LHS is
!   defined (F2018 10.2.1.3).
module pointer_array_overlap_04_mod
    implicit none
    type :: radial_t
        real(8), pointer :: wwylm(:,:)
    end type
    type :: idx_t
        integer :: t
    end type
    type :: holder_t
        real(8) :: vals(4)
        integer :: idx(3)
    end type
contains
    subroutine accumulate_non_target(i, rad, F_rad, nx, k, aux_k)
        type(idx_t), intent(in) :: i
        type(radial_t), intent(in) :: rad(:)
        integer, intent(in) :: nx, k
        real(8), intent(in) :: F_rad(4, 3, nx)
        real(8), intent(out) :: aux_k(3)
        integer :: ix
        aux_k = 0.0d0
        do ix = 1, nx
            aux_k(1:3) = aux_k(1:3) + F_rad(k, 1:3, ix) * rad(i%t)%wwylm(ix, 1)
        end do
    end subroutine
end module

program pointer_array_overlap_04
    use pointer_array_overlap_04_mod
    implicit none
    type(idx_t) :: idx
    type(radial_t) :: rad(2)
    type(holder_t) :: h_plain
    type(holder_t), target :: h_tgt
    real(8), target :: w1(4, 1), w2(4, 1), t_arr(8)
    real(8), pointer :: p(:)
    real(8) :: F_rad(4, 3, 4), aux_k(3), y(4)
    integer :: idx_arr(3), ix, j

    ! (1) Non-TARGET dummy updated in place with pointer component in RHS
    idx%t = 1
    w1(:, 1) = [1.0d0, 2.0d0, 3.0d0, 4.0d0]
    w2(:, 1) = [10.0d0, 20.0d0, 30.0d0, 40.0d0]
    rad(1)%wwylm => w1
    rad(2)%wwylm => w2
    do ix = 1, 4
        do j = 1, 3
            F_rad(1, j, ix) = dble(j * ix)
        end do
    end do
    call accumulate_non_target(idx, rad, F_rad, 4, 1, aux_k)
    if (abs(aux_k(1) - 30.0d0) > 1.0d-12) error stop 1
    if (abs(aux_k(2) - 60.0d0) > 1.0d-12) error stop 2
    if (abs(aux_k(3) - 90.0d0) > 1.0d-12) error stop 3

    ! (2) Non-TARGET local array updated in place with standalone pointer in RHS
    p => w1(:, 1)
    y = [1.0d0, 1.0d0, 1.0d0, 1.0d0]
    y(1:4) = y(1:4) + p(1:4) * 2.0d0
    do j = 1, 4
        if (abs(y(j) - (1.0d0 + 2.0d0 * dble(j))) > 1.0d-12) error stop 4
    end do

    ! (3) Non-TARGET derived-type component updated with pointer component in RHS
    h_plain%vals = 0.0d0
    do ix = 1, 4
        h_plain%vals(1:3) = h_plain%vals(1:3) + F_rad(1, 1:3, ix) * rad(idx%t)%wwylm(ix, 1)
    end do
    if (abs(h_plain%vals(1) - 30.0d0) > 1.0d-12) error stop 5
    if (abs(h_plain%vals(2) - 60.0d0) > 1.0d-12) error stop 6
    if (abs(h_plain%vals(3) - 90.0d0) > 1.0d-12) error stop 7

    ! (4) TARGET array aliased by a pointer in an expression:
    ! reads_target_only_in_place must reject in-place lowering and use a
    ! temporary.
    t_arr = [(dble(j), j = 1, 8)]
    p => t_arr
    t_arr(2:8) = t_arr(2:8) + p(1:7)
    do j = 1, 7
        if (abs(t_arr(j + 1) - dble(2 * j + 1)) > 1.0d-12) error stop 8
    end do

    ! (5) TARGET derived-type object whose component is aliased by a pointer
    h_tgt%vals = [1.0d0, 2.0d0, 3.0d0, 4.0d0]
    p => h_tgt%vals
    h_tgt%vals(2:4) = p(1:3)
    if (abs(h_tgt%vals(1) - 1.0d0) > 1.0d-12) error stop 9
    if (abs(h_tgt%vals(2) - 1.0d0) > 1.0d-12) error stop 10
    if (abs(h_tgt%vals(3) - 2.0d0) > 1.0d-12) error stop 11
    if (abs(h_tgt%vals(4) - 3.0d0) > 1.0d-12) error stop 12

    ! (6) Non-TARGET LHS read in the base subscript of a pointer component:
    ! idx_arr(1) changes from 1 to 2 on element 1, so elements 2 and 3 must
    ! still read rad(1)%wwylm, not rad(2)%wwylm.
    idx_arr = [1, 1, 1]
    idx_arr(1:3) = idx_arr(1:3) + int(rad(idx_arr(1))%wwylm(1:3, 1))
    if (idx_arr(1) /= 2) error stop 13
    if (idx_arr(2) /= 3) error stop 14
    if (idx_arr(3) /= 4) error stop 15

    ! (7) ASSOCIATE name aliasing a non-TARGET derived-type component
    ! (F2018 11.1.3.3): must not be treated as disjoint from h_plain%vals.
    h_plain%vals = [1.0d0, 2.0d0, 3.0d0, 4.0d0]
    associate (b => h_plain%vals(1))
        h_plain%vals(1:4) = h_plain%vals(1:4) + b
    end associate
    do j = 1, 4
        if (abs(h_plain%vals(j) - dble(j + 1)) > 1.0d-12) error stop 16
    end do

    ! (8) Nested ASSOCIATE names aliasing a non-TARGET derived-type component
    h_plain%vals = [1.0d0, 2.0d0, 3.0d0, 4.0d0]
    associate (x => h_plain%vals)
        associate (b => x(1))
            h_plain%vals(1:4) = h_plain%vals(1:4) + b
        end associate
    end associate
    do j = 1, 4
        if (abs(h_plain%vals(j) - dble(j + 1)) > 1.0d-12) error stop 17
    end do

    ! (9) ASSOCIATE name aliasing a non-TARGET component used in the base
    ! subscript of a pointer component
    h_plain%idx = [1, 1, 1]
    associate (k => h_plain%idx(1))
        h_plain%idx(1:3) = h_plain%idx(1:3) + int(rad(k)%wwylm(1:3, 1))
    end associate
    if (h_plain%idx(1) /= 2) error stop 18
    if (h_plain%idx(2) /= 3) error stop 19
    if (h_plain%idx(3) /= 4) error stop 20

    print *, "OK"
end program pointer_array_overlap_04
