! Coindexed objects that a statement defines other than as the target of
! an assignment: actual arguments of procedures and intrinsic subroutines
! that define them. Each is read, defined, and written back to the other
! image. (Input items are checked by the reference test
! coarray_internal_io_01: a READ here would make CI treat this test as
! depending on files.)
module coarrays_98_m
    implicit none
contains
    subroutine set_out(v)
        integer, intent(out) :: v(:)
        v = [70, 80]
    end subroutine

    subroutine add_one(k)
        integer, intent(inout) :: k
        k = k + 1
    end subroutine

    integer function take(k)
        integer, intent(out) :: k
        k = 5
        take = 1
    end function

    subroutine define_in_dummy(x)
        integer :: x(:)[*]
        integer :: n
        n = num_images()
        if (this_image() == 1) call set_out(x(1:2)[n])
    end subroutine
end module

program coarrays_98
    use coarrays_98_m
    implicit none
    integer :: a(6)[*], b(4)[*], s[*], i, n, j
    real :: r(4)[*]
    n = num_images()
    a = [(10*i, i = 1, 6)]
    b = -1
    s = 0
    r = -1.0
    sync all
    if (this_image() == 1) then
        call random_number(r(1:2)[n])
        call set_out(a(5:6)[n])
        call add_one(s[n])
        j = take(b(4)[n])
        if (j /= 1) error stop 1
    end if
    sync all
    call define_in_dummy(b)
    sync all
    if (this_image() == n) then
        if (any(a /= [10, 20, 30, 40, 70, 80])) error stop 2
        if (s /= 1) error stop 3
        if (any(r(1:2) < 0.0) .or. any(r(3:4) /= -1.0)) error stop 4
        if (any(b /= [70, 80, -1, 5])) error stop 5
    end if
    sync all
    if (this_image() == 1) print *, "ok"
end program
