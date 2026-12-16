program test_ieee_real8_only_01
    ! A program that uses ieee_arithmetic only with real(8) gets no code of
    ! its real(10) or real(16) specifics: the LLVM reference of this test has
    ! no fp128 or x86_fp80, which not every target can compile.
    use, intrinsic :: ieee_arithmetic
    implicit none
    real(8) :: x
    x = 1
    if (ieee_is_nan(x)) error stop
end program
