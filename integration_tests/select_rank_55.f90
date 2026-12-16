! RANK (*) of SELECT RANK is selected for an assumed-size selector, which a C
! descriptor marks with the extent -1 in its last dimension, before RANK (n);
! RANK (n) never selects it, and without RANK (*) RANK DEFAULT does (#17322)
module select_rank_55_m
    use iso_c_binding, only: c_int
    implicit none
contains
    ! which: 1 = rank (*), 2 = rank (1), 3 = rank (2), 4 = rank default
    subroutine star(x, which, s) bind(c, name="select_rank_55_star")
        integer(c_int), intent(in) :: x(..)
        integer(c_int), intent(out) :: which, s
        select rank (x)
        rank (1)
            which = 2
            s = size(x)
        rank (*)
            which = 1
            s = sum(x(1:3) * [1, 10, 100])
        rank (2)
            which = 3
            s = size(x)
        rank default
            which = 4
            s = -1
        end select
    end subroutine

    subroutine no_star(x, which) bind(c, name="select_rank_55_no_star")
        integer(c_int), intent(in) :: x(..)
        integer(c_int), intent(out) :: which
        select rank (x)
        rank (1)
            which = 2
        rank default
            which = 4
        end select
    end subroutine

    subroutine star_assoc(x, s) bind(c, name="select_rank_55_star_assoc")
        integer(c_int), intent(inout) :: x(..)
        integer(c_int), intent(out) :: s
        s = -1
        select rank (y => x)
        rank (*)
            s = y(1) + 10*y(2) + 100*y(3)
            y(3) = 42
        rank (1)
            s = -2
        end select
    end subroutine
end module

program select_rank_55
    use iso_c_binding, only: c_int
    use select_rank_55_m, only: star
    implicit none
    interface
        subroutine c_star(rank, last_extent, which, s) &
                bind(c, name="select_rank_55_c_star")
            import :: c_int
            integer(c_int), value :: rank, last_extent
            integer(c_int), intent(out) :: which, s
        end subroutine
        integer(c_int) function c_no_star() bind(c, name="select_rank_55_c_no_star")
            import :: c_int
        end function
        integer(c_int) function c_star_assoc(s) bind(c, name="select_rank_55_c_star_assoc")
            import :: c_int
            integer(c_int), intent(out) :: s
        end function
    end interface
    integer(c_int) :: which, s, a(4)

    call c_star(1, -1, which, s)
    print *, which, s
    if (which /= 1) error stop 1
    if (s /= 321) error stop 2

    call c_star(1, 3, which, s)
    print *, which, s
    if (which /= 2) error stop 3
    if (s /= 3) error stop 4

    call c_star(2, -1, which, s)
    print *, which, s
    if (which /= 1) error stop 5
    if (s /= 321) error stop 6

    call c_star(2, 3, which, s)
    print *, which, s
    if (which /= 3) error stop 7
    if (s /= 6) error stop 8

    which = c_no_star()
    print *, which
    if (which /= 4) error stop 9

    if (c_star_assoc(s) /= 42) error stop 10
    print *, s
    if (s /= 321) error stop 11

    a = [5, 6, 7, 8]
    call star(a, which, s)
    print *, which, s
    if (which /= 2) error stop 12
    if (s /= 4) error stop 13
end program
