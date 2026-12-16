module template_move_alloc_01_m
    implicit none

    type :: Point
        integer :: x
        integer :: y
    end type Point

    template ma_tmpl {T}
        deferred type :: T
    contains
        subroutine swap_arr(a, b)
            type(T), allocatable, intent(inout) :: a(:), b(:)
            type(T), allocatable :: tmp(:)
            call move_alloc(a, tmp)
            call move_alloc(b, a)
            call move_alloc(tmp, b)
        end subroutine
    end template

end module template_move_alloc_01_m

program template_move_alloc_01
    use template_move_alloc_01_m
    implicit none
    instantiate ma_tmpl {integer}, only: swap_i => swap_arr
    instantiate ma_tmpl {real(8)}, only: swap_r => swap_arr
    instantiate ma_tmpl {Point}, only: swap_p => swap_arr

    integer, allocatable :: ia(:), ib(:)
    real(8), allocatable :: ra(:), rb(:)
    type(Point), allocatable :: pa(:), pb(:)

    allocate(ia(3), ib(2))
    ia = [1, 2, 3]
    ib = [9, 8]
    call swap_i(ia, ib)
    if (size(ia) /= 2 .or. ia(1) /= 9 .or. ia(2) /= 8) error stop 1
    if (size(ib) /= 3 .or. ib(1) /= 1 .or. ib(3) /= 3) error stop 2

    allocate(ra(2), rb(1))
    ra = [1.5_8, 2.5_8]
    rb = [7.25_8]
    call swap_r(ra, rb)
    if (size(ra) /= 1 .or. abs(ra(1) - 7.25_8) > 1.0e-12_8) error stop 3
    if (size(rb) /= 2 .or. abs(rb(2) - 2.5_8) > 1.0e-12_8) error stop 4

    allocate(pa(1), pb(2))
    pa(1) = Point(1, 2)
    pb(1) = Point(3, 4)
    pb(2) = Point(5, 6)
    call swap_p(pa, pb)
    if (size(pa) /= 2 .or. pa(2)%x /= 5 .or. pa(2)%y /= 6) error stop 5
    if (size(pb) /= 1 .or. pb(1)%x /= 1 .or. pb(1)%y /= 2) error stop 6
end program template_move_alloc_01
