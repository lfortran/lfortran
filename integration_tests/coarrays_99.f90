! A value shorter than a character(len=*) coarray dummy is padded with
! blanks when assigned to a coindexed object of it, and the allocatable
! coarray component of a local object is deallocated when the procedure
! returns.
module coarrays_99_m
    implicit none
    type :: t
        real, allocatable :: c(:)[:]
    end type
contains
    subroutine set_chars(c, d)
        character(len=*) :: c[*]
        character(len=*) :: d(:)[*]
        integer :: n
        n = num_images()
        if (this_image() == 1) then
            c[n] = "x"
            d(1:2)[n] = ["p", "q"]
        end if
    end subroutine

    subroutine work(k)
        integer, intent(in) :: k
        type(t) :: o
        allocate(o%c(4000000)[*])
        o%c(1) = k
        sync all
        if (o%c(1)[num_images()] /= k) error stop 1
    end subroutine
end module

program coarrays_99
    use coarrays_99_m
    implicit none
    character(len=3) :: a[*], b(3)[*]
    integer :: k, n
    n = num_images()
    a = "abc"
    b = "zzz"
    sync all
    call set_chars(a, b)
    sync all
    if (this_image() == n) then
        if (a /= "x") error stop 2
        if (b(1) /= "p" .or. b(2) /= "q" .or. b(3) /= "zzz") error stop 3
    end if
    ! Each call allocates 16 MB of the shared heap, which is only enough
    ! for all of them if each is deallocated on return.
    do k = 1, 200
        call work(k)
    end do
    if (this_image() == 1) print *, "ok"
end program
