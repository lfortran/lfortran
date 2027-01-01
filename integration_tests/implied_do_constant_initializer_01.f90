! An initializer with an implied do loop is a constant expression: its value is
! used, and no item is evaluated at run time. The loop variables have negative
! initial values, so that `repeat` aborts if it is called with one of them.
module implied_do_constant_initializer_01_mod
    implicit none
    integer :: k = -5
    integer, parameter :: mod_const(3) = [(len_trim(repeat("a", k)), k = 1, 3)]
    integer :: mod_var(3) = [(len_trim(repeat("a", k)), k = 1, 3)]
    type :: t
        integer :: w(3) = [(len_trim(repeat("a", k)), k = 1, 3)]
    end type
contains
    subroutine saved(expected)
        integer, intent(in) :: expected(3)
        integer, save :: i = -5
        integer :: v(3) = [(len_trim(repeat("a", i)), i = 1, 3)]
        if (any(v /= expected)) error stop 1
        v = v + 1
    end subroutine
end module

program implied_do_constant_initializer_01
    use implied_do_constant_initializer_01_mod
    implicit none
    integer :: i = -5, j = -7
    integer, parameter :: c(3) = [(len_trim(repeat("a", i)), i = 1, 3)]
    integer, parameter :: scaled(3) = 2*[(len_trim(repeat("a", i)), i = 1, 3)]
    integer, parameter :: nested(4) = [((len_trim(repeat("a", i + j)), i = 1, 2), j = 1, 2)]
    integer, parameter :: matrix(2, 2) = &
        reshape([(len_trim(repeat("a", i)), i = 1, 4)], [2, 2])
    integer, parameter :: joined(3) = [(len_trim(repeat("a", i) // "b "), i = 1, 3)]
    integer, parameter :: beside(4) = [9, (len_trim(repeat("a", i)), i = 1, 2), 8]
    real, parameter :: r(3) = [(real(len_trim(repeat("a", i))), i = 1, 3)]
    integer :: v(3) = [(len_trim(repeat("a", i)), i = 1, 3)]
    type(t) :: x
    ! These take minutes to compile if each element gets an assignment
    real(8) :: large(65000) = [(real(i, 8)/8, i = 1, 65000)]
    real(8) :: large_scaled(65000) = 2*[(real(i, 8)/8, i = 1, 65000)]
    real(8) :: large_reverse(65000) = [(real(i, 8)/8, i = 65000, 1, -1)]
    character(3) :: large_char(65000) = [(achar(65 + mod(i, 26)) // "ab", i = 1, 65000)]

    if (any(mod_const /= [1, 2, 3])) error stop 2
    if (any(mod_var /= [1, 2, 3])) error stop 3
    if (any(x%w /= [1, 2, 3])) error stop 4
    call saved([1, 2, 3])
    call saved([2, 3, 4])
    if (any(c /= [1, 2, 3])) error stop 5
    if (any(scaled /= [2, 4, 6])) error stop 6
    if (any(nested /= [2, 3, 3, 4])) error stop 7
    if (any(matrix(:, 1) /= [1, 2]) .or. any(matrix(:, 2) /= [3, 4])) error stop 8
    if (any(joined /= [2, 3, 4])) error stop 9
    if (any(beside /= [9, 1, 2, 8])) error stop 10
    if (any(abs(r - [1.0, 2.0, 3.0]) > 1e-6)) error stop 11
    if (any(v /= [1, 2, 3])) error stop 12
    v(2) = 7
    if (any(v /= [1, 7, 3])) error stop 13
    block
        integer, parameter :: b(3) = [(len_trim(repeat("a", i)), i = 1, 3)]
        if (any(b /= [1, 2, 3])) error stop 14
    end block
    if (abs(sum(large) - 264066562.5d0) > 1d-3) error stop 16
    if (abs(sum(large_scaled) - 528133125.0d0) > 1d-3) error stop 17
    if (abs(large_reverse(1) - 8125) > 1d-9) error stop 18
    if (abs(large_reverse(65000) - 0.125d0) > 1d-9) error stop 19
    if (large_char(1) /= "Bab" .or. large_char(65000) /= "Aab") error stop 20
    large(65000) = -1
    if (large(65000) > 0 .or. abs(large(64999) - 8124.875d0) > 1d-9) error stop 21
    ! The loops do not change their variable
    if (k /= -5) error stop 15
    print *, "ok"
end program
