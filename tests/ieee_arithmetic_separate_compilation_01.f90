! Units compiled on their own (module, submodule, block, block data) define
! only the procedures of an intrinsic module that they call: every unit that
! calls one defines its own copy.
module ieee_arithmetic_separate_compilation_01
    use, intrinsic :: ieee_arithmetic
    implicit none
    interface
        module logical function is_nan_subm(x)
            real(8), intent(in) :: x
        end function
    end interface
contains
    logical function is_nan_8(x)
        real(8), intent(in) :: x
        is_nan_8 = ieee_is_nan(x)
    end function
    logical function is_nan_block(x)
        real(8), intent(in) :: x
        blk: block
            use, intrinsic :: ieee_arithmetic
            is_nan_block = ieee_is_nan(x)
        end block blk
    end function
end module

submodule (ieee_arithmetic_separate_compilation_01) ieee_arithmetic_separate_compilation_01_sub
    use, intrinsic :: ieee_arithmetic
    implicit none
contains
    module logical function is_nan_subm(x)
        real(8), intent(in) :: x
        is_nan_subm = ieee_is_nan(x)
    end function
end submodule

block data ieee_arithmetic_separate_compilation_01_bd
    use, intrinsic :: ieee_arithmetic
    implicit none
    integer :: a
    common /ieee_sc_cb/ a
    data a /1/
end block data
