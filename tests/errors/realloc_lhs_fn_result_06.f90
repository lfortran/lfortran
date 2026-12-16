module realloc_lhs_fn_result_06_m
    implicit none

contains

    function make_array(s) result(y)
        character(*), intent(in) :: s
        real :: y(len(s))
        y = 1.0
    end function make_array

end module realloc_lhs_fn_result_06_m

program realloc_lhs_fn_result_06
    use realloc_lhs_fn_result_06_m, only: make_array
    implicit none

    real, allocatable :: x(:)

    ! Without --realloc-lhs-arrays the left hand side stays unallocated;
    ! string_length_arguments appends the hidden length of `s` after the
    ! lowered result argument, and the runtime error must still name `x`
    ! rather than an internal subroutine argument.
    x = make_array("abc")

    if (size(x) /= 3) error stop
end program realloc_lhs_fn_result_06
