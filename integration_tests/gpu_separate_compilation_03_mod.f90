! Pure bind(c) procedures in a separately compiled module, called from a
! `do concurrent` loop offloaded to the GPU.
module gpu_separate_compilation_03_mod
    use iso_c_binding, only: c_int
    implicit none
contains

    pure integer(c_int) function kb() bind(c)
        kb = 1
    end function

    pure integer(c_int) function kb_named(x) bind(c, name="gpu_sep_kb_named")
        integer(c_int), intent(in) :: x
        kb_named = 2 * x + 1
    end function

    pure subroutine kb_sub(x, y) bind(c)
        integer(c_int), intent(in) :: x
        integer(c_int), intent(out) :: y
        y = x + 10
    end subroutine

    pure integer(c_int) function call_kb(x)
        integer(c_int), intent(in) :: x
        call_kb = kb() + kb_named(x)
    end function

end module
