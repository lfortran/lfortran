! F2018 14.2.2: USE module-nature diagnostics.

module my_user_mod
    integer, parameter :: x = 42
end module

module lfortran_intrinsic_ieee_arithmetic
    integer, parameter :: fake = 1
end module

subroutine test_intrinsic_user_mod()
    use, intrinsic :: my_user_mod, only: x
end subroutine

subroutine test_nonintrinsic_missing()
    use, non_intrinsic :: iso_fortran_env, only: int32
end subroutine

subroutine test_internal_name_conflict()
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
end subroutine

module iso_fortran_env
    integer, parameter :: my_val = 99
end module

subroutine test_both_natures_same_scope()
    use, intrinsic :: iso_fortran_env, only: int32
    use, non_intrinsic :: iso_fortran_env, only: my_val
end subroutine

subroutine test_intrinsic_and_unspecified_same_scope()
    use, intrinsic :: iso_fortran_env, only: int32
    use :: iso_fortran_env, only: my_val
end subroutine

program test_block_conflict
    block
        use, intrinsic :: iso_fortran_env, only: int32
        use, non_intrinsic :: iso_fortran_env, only: my_val
    end block
end program
