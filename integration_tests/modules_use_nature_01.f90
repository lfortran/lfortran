module iso_fortran_env
    integer, parameter :: user_env_val = 99
end module

module ieee_arithmetic
    integer, parameter :: user_ieee_val = 77
end module

program modules_use_nature_01
    implicit none
    call test_intrinsic_env()
    call test_nonintrinsic_env()
    call test_unspecified_env()
    call test_nonintrinsic_ieee()
    call test_unspecified_ieee()
    call test_intrinsic_ieee()
    call test_block_scopes()
contains
    subroutine test_intrinsic_env()
        use, intrinsic :: iso_fortran_env, only: int32
        if (int32 /= 4) error stop 1
    end subroutine

    subroutine test_nonintrinsic_env()
        use, non_intrinsic :: iso_fortran_env, only: user_env_val
        if (user_env_val /= 99) error stop 2
    end subroutine

    subroutine test_unspecified_env()
        use :: iso_fortran_env, only: user_env_val
        if (user_env_val /= 99) error stop 3
    end subroutine

    subroutine test_nonintrinsic_ieee()
        use, non_intrinsic :: ieee_arithmetic, only: user_ieee_val
        if (user_ieee_val /= 77) error stop 4
    end subroutine

    subroutine test_unspecified_ieee()
        use :: ieee_arithmetic, only: user_ieee_val
        if (user_ieee_val /= 77) error stop 5
    end subroutine

    subroutine test_intrinsic_ieee()
        use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
        if (ieee_is_nan(1.0)) error stop 6
    end subroutine

    subroutine test_block_scopes()
        block
            use, intrinsic :: iso_fortran_env, only: int32
            if (int32 /= 4) error stop 7
        end block
        block
            use, non_intrinsic :: iso_fortran_env, only: user_env_val
            if (user_env_val /= 99) error stop 8
        end block
    end subroutine
end program
