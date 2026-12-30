! ISNAN of scalar pointers, allocatables and components
program isnan_pointer_01
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    implicit none
    type :: image
        real, pointer :: val(:,:) => null()
        real(8), pointer :: peak => null()
        real, allocatable :: noise
    end type
    type(image) :: im
    real, pointer :: a, b
    real(8), allocatable :: c
    real, target :: zero = 0
    integer :: i, n
    allocate (im%val(3, 2), im%peak, im%noise, c)
    im%val = 1
    im%val(2, 2) = ieee_value(zero, ieee_quiet_nan)
    im%peak = 2
    im%noise = im%val(2, 2)
    c = im%noise
    n = 0
    do i = 1, 3
        a => im%val(i, 1)
        b => im%val(i, 2)
        if (isnan(a) .or. isnan(b)) n = n + i
        if (isnan(a)) error stop 1
    end do
    if (n /= 2) error stop 2
    if (isnan(im%peak)) error stop 3
    if (.not. isnan(im%noise)) error stop 4
    if (.not. isnan(c)) error stop 5
    c = 1
    if (isnan(c)) error stop 6
    a => zero
    if (isnan(a)) error stop 7
    if (.not. present_nan(b, c)) print *, "none"
    deallocate (im%val, im%peak)
    print *, "ok", n
contains
    logical function present_nan(p, q)
        real, pointer, intent(in) :: p
        real(8), allocatable, intent(in) :: q
        present_nan = isnan(p) .or. isnan(q)
    end function
end program
