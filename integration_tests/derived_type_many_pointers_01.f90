module derived_type_many_pointers_01_mod
    ! A local variable with thousands of array descriptors: the time to compile
    ! their initialization was quadratic in their number (minutes for this file).
    implicit none
    type :: leaf_t
        real, pointer :: p1(:,:), p2(:,:), p3(:,:), p4(:,:), p5(:,:), p6(:,:), p7(:,:), p8(:,:), &
        p9(:,:), p10(:,:), p11(:,:), p12(:,:), p13(:,:), p14(:,:), p15(:,:), p16(:,:)
    end type
    type :: branch_t
        type(leaf_t) :: l1, l2, l3, l4, l5, l6, l7, l8, &
        l9, l10, l11, l12, l13, l14, l15, l16
    end type
    type :: tree_t
        integer :: n
        type(branch_t) :: b1, b2, b3, b4, b5, b6, b7, b8, &
        b9, b10, b11, b12
    end type
contains
    subroutine use_tree(k)
        integer, intent(out) :: k
        type(tree_t) :: x
        nullify(x%b1%l1%p1, x%b12%l16%p16)
        call fill(x)
        k = x%n
        if (.not. associated(x%b12%l16%p16)) error stop 1
        if (any(shape(x%b12%l16%p16) /= [2, 3])) error stop 2
        if (any(x%b12%l16%p16 /= 7.0)) error stop 3
        if (associated(x%b1%l1%p1)) error stop 4
        deallocate(x%b12%l16%p16)
    end subroutine

    subroutine fill(x)
        type(tree_t), intent(inout) :: x
        x%n = 3
        allocate(x%b12%l16%p16(2,3))
        x%b12%l16%p16 = 7.0
    end subroutine
end module

program derived_type_many_pointers_01
    use derived_type_many_pointers_01_mod, only: use_tree
    implicit none
    integer :: k
    call use_tree(k)
    if (k /= 3) error stop 5
    print *, "ok"
end program
