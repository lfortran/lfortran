module data_implied_do_16_mod
    implicit none
    integer, parameter :: nu = 5
    integer :: iu
    character(8) :: dimm(nu)
    character(10) :: name(nu)
    real(8) :: unit(nu)

    ! Multiple sequential implied-do DATA statements initializing disjoint
    ! slices of multiple module arrays of different types.
    data (dimm(iu), name(iu), unit(iu), iu=1, 2) / &
        'mass    ', 'g         ', 1.d-3, &
        'mass',     'kg',         1.d0 /

    data (dimm(iu), name(iu), unit(iu), iu=3, 5) / &
        'length  ', 'm         ', 1.d0, &
        'length  ', 'cm        ', 1.d-2, &
        'length',   'nm',         1.d-9 /

    ! Single implied-do DATA statement initializing multiple module arrays.
    integer :: a(3)
    character(6) :: labels(3)
    real(8) :: scales(3)
    data (a(iu), labels(iu), scales(iu), iu=1, 3) / &
        10, 'alpha', 0.5d0, &
        20, 'beta  ', 1.5d0, &
        30, 'gamma', 2.5d0 /

    ! Structure component of an array element together with a plain array.
    type :: pair_t
        integer :: x(2)
    end type
    type(pair_t) :: pairs(2)
    integer :: ys(2)
    data (pairs(iu)%x(1), ys(iu), iu=1, 2) / 1, 10, 2, 20 /
end module data_implied_do_16_mod

program data_implied_do_16
    use data_implied_do_16_mod, only: dimm, name, unit, a, labels, scales, pairs, ys
    implicit none

    if (dimm(1) /= 'mass    ') error stop 1
    if (dimm(2) /= 'mass    ') error stop 2
    if (dimm(3) /= 'length  ') error stop 3
    if (dimm(4) /= 'length  ') error stop 4
    if (dimm(5) /= 'length  ') error stop 5

    if (name(1) /= 'g         ') error stop 6
    if (name(2) /= 'kg        ') error stop 7
    if (name(3) /= 'm         ') error stop 8
    if (name(4) /= 'cm        ') error stop 9
    if (name(5) /= 'nm        ') error stop 10

    if (abs(unit(1) - 1.d-3) > 1.d-15) error stop 11
    if (abs(unit(2) - 1.d0) > 1.d-15) error stop 12
    if (abs(unit(3) - 1.d0) > 1.d-15) error stop 13
    if (abs(unit(4) - 1.d-2) > 1.d-15) error stop 14
    if (abs(unit(5) - 1.d-9) > 1.d-20) error stop 15

    if (any(a /= [10, 20, 30])) error stop 16
    if (labels(1) /= 'alpha ') error stop 17
    if (labels(2) /= 'beta  ') error stop 18
    if (labels(3) /= 'gamma ') error stop 19
    if (any(abs(scales - [0.5d0, 1.5d0, 2.5d0]) > 1.d-15)) error stop 20

    if (pairs(1)%x(1) /= 1 .or. pairs(2)%x(1) /= 2) error stop 21
    if (any(ys /= [10, 20])) error stop 22
end program data_implied_do_16
