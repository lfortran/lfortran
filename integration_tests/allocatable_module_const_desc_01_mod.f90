module allocatable_module_const_desc_01_mod
    implicit none
    real(8), allocatable :: mod_vals(:)
    real(8), allocatable :: mod_mat(:,:)
    integer, allocatable :: mod_flags(:)
contains

    subroutine init_arrays(n)
        integer, intent(in) :: n
        integer :: i, j
        allocate(mod_vals(n))
        allocate(mod_mat(n, 2))
        allocate(mod_flags(n))
        do i = 1, n
            mod_vals(i) = real(i, 8) * 1.5d0
            mod_flags(i) = mod(i, 2)
            do j = 1, 2
                mod_mat(i, j) = real(i * 10 + j, 8)
            end do
        end do
    end subroutine

    function conditional_sum(n, thresh) result(res)
        integer, intent(in) :: n
        integer, intent(in) :: thresh
        real(8) :: res
        integer :: i
        res = 0.0d0
        do i = 1, n
            if (mod_flags(i) >= thresh) then
                res = res + mod_vals(i) + mod_mat(i, 1)
            end if
        end do
    end function

    subroutine grow_with_move_alloc(new_n)
        integer, intent(in) :: new_n
        real(8), allocatable :: tmp(:)
        integer :: i, old_n
        old_n = size(mod_vals)
        allocate(tmp(new_n))
        do i = 1, min(old_n, new_n)
            tmp(i) = mod_vals(i)
        end do
        do i = old_n + 1, new_n
            tmp(i) = real(i, 8) * 2.0d0
        end do
        call move_alloc(tmp, mod_vals)
    end subroutine

    subroutine reset_and_reallocate(new_n)
        integer, intent(in) :: new_n
        integer :: i
        deallocate(mod_vals, mod_mat, mod_flags)
        allocate(mod_vals(new_n))
        allocate(mod_mat(new_n, 2))
        allocate(mod_flags(new_n))
        do i = 1, new_n
            mod_vals(i) = real(i, 8) * 3.0d0
            mod_mat(i, 1) = real(i, 8)
            mod_mat(i, 2) = real(i * 2, 8)
            mod_flags(i) = 1
        end do
    end subroutine

end module allocatable_module_const_desc_01_mod
