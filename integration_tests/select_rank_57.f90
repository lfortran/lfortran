! An assumed-size array and a C descriptor: the extent of the last dimension
! is -1 (F2018 18.5.3). Fortran passes an assumed-size array to a bind(c)
! assumed-rank dummy, and C passes such a descriptor to a Fortran procedure,
! where SELECT RANK runs the `rank (*)` block.
module select_rank_57_m
    use iso_c_binding, only: c_int, c_double
    implicit none
    interface
        ! 100 * rank + first extent, negative if the last extent is not -1
        integer(c_int) function select_rank_57_c_shape(x) bind(c)
            import :: c_int
            type(*), intent(in) :: x(..)
        end function

        integer(c_int) function select_rank_57_c_call() bind(c)
            import :: c_int
        end function
    end interface
contains
    integer(c_int) function sum3(x) bind(c, name="select_rank_57_sum3")
        integer(c_int), intent(in) :: x(..)
        sum3 = -1
        select rank (x)
        rank (1)
            sum3 = -2
        rank (*)
            sum3 = x(1) + x(2) + x(3)
        end select
    end function

    subroutine rank_1(a)
        integer(c_int), intent(in) :: a(*)
        if (select_rank_57_c_shape(a) /= 99) error stop "a(*) to C"
    end subroutine

    subroutine rank_2(a)
        integer(c_int), intent(in) :: a(2, *)
        if (select_rank_57_c_shape(a) /= 202) error stop "a(2, *) to C"
    end subroutine

    subroutine rank_3(a)
        real(c_double), intent(in) :: a(3, 2, *)
        if (select_rank_57_c_shape(a) /= 303) error stop "a(3, 2, *) to C"
    end subroutine
end module

program select_rank_57
    use select_rank_57_m
    implicit none
    integer(c_int) :: x(2, 3)
    real(c_double) :: r(3, 2, 2)
    x = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    r = 1
    call rank_1(x)
    call rank_2(x)
    call rank_3(r)
    ! An array that is not assumed-size has its own last extent.
    if (select_rank_57_c_shape(x) /= -202) error stop "x(2, 3) to C"
    if (select_rank_57_c_call() /= 27) error stop "C to rank (*)"
    print *, "ok"
end program
