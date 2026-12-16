module arrays_alias_scopes_01_mod
    use iso_c_binding, only: c_loc, c_f_pointer, c_ptr
    implicit none
contains
    pure subroutine ladder_apply(source, values, map, scale, right)
        real(8), dimension(:, :), intent(in) :: source
        real(8), dimension(:, :), intent(out) :: values
        integer, dimension(:, :), intent(in) :: map
        real(8), intent(in) :: scale
        logical, intent(in) :: right
        integer :: i, j
        real(8) :: second_scale(size(map, 2))

        second_scale = -real(map(4, :), 8)
        if (right) then
            do j = 1, size(map, 2)
                do i = 1, size(values, 1)
                    values(i, j) = scale * source(i, map(2, j)) + &
                                   second_scale(j) * source(i, map(3, j))
                end do
            end do
        else
            do j = 1, size(values, 2)
                do i = 1, size(map, 2)
                    values(i, j) = scale * source(map(2, i), j) + &
                                   second_scale(i) * source(map(3, i), j)
                end do
            end do
        end if
    end subroutine ladder_apply

    subroutine test_cloc_alias(arr)
        real(8), target, intent(inout) :: arr(4)
        type(c_ptr) :: p
        real(8), pointer :: fp(:)
        p = c_loc(arr(1))
        call c_f_pointer(p, fp, [4])
        arr(1) = 5.0d0
        fp(1) = fp(1) + 7.0d0
        if (abs(arr(1) - 12.0d0) > 1.0d-12) error stop 3
    end subroutine test_cloc_alias
end module arrays_alias_scopes_01_mod

program arrays_alias_scopes_01
    use arrays_alias_scopes_01_mod, only: ladder_apply, test_cloc_alias
    implicit none
    real(8) :: src(6, 4), dst(6, 4), arr(4)
    integer :: map(4, 3), i, j

    do j = 1, 4
        do i = 1, 6
            src(i, j) = real(i + 10 * j, 8)
        end do
    end do
    dst = 0.0d0
    map(1, :) = [1, 2, 3]
    map(2, :) = [2, 3, 4]
    map(3, :) = [1, 2, 3]
    map(4, :) = [1, 2, 3]

    ! Pass a column-contiguous 2D slice (triggers strided descriptor path)
    call ladder_apply(src(2:5, 1:4), dst(2:5, 1:3), map, 2.0d0, .true.)
    do j = 1, 3
        do i = 1, 4
            if (abs(dst(i + 1, j) - (2.0d0 * src(i + 1, map(2, j)) - &
                    real(map(4, j), 8) * src(i + 1, map(3, j)))) > 1.0d-12) error stop 1
        end do
    end do

    call ladder_apply(src(1:4, 2:4), dst(1:3, 2:4), map, 2.0d0, .false.)
    do j = 1, 3
        do i = 1, 3
            if (abs(dst(i, j + 1) - (2.0d0 * src(map(2, i), j + 1) - &
                    real(map(4, i), 8) * src(map(3, i), j + 1))) > 1.0d-12) error stop 2
        end do
    end do

    arr = 0.0d0
    call test_cloc_alias(arr)
    print *, "ok"
end program arrays_alias_scopes_01
