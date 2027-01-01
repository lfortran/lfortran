! The variable of an implied do loop in the initial value of a variable has the
! loop as its scope. A variable of the program with the same name keeps its value.
program implied_do_initial_value_scope_01
    implicit none
    type :: t
        integer :: n
        integer :: a(3)
    end type
    integer :: i = -5, j = -6, l
    integer(8) :: k = -7
    integer :: common_var, first, second
    integer, target :: tgt = -10
    common /block/ common_var
    equivalence (first, second)
    data l /-8/, first /-9/
    integer :: squares(3) = [(i*i, i = 1, 3)]
    integer, save :: saved(3) = [(i + 1, i = 1, 3)]
    integer, parameter :: constant(3) = [(3*i, i = 1, 3)]
    ! The inner bound depends on the outer variable
    integer :: triangle(6) = [((10*i + j, j = 1, i), i = 1, 3)]
    integer :: twice(4) = [(i, i = 1, 2), (10*i, i = 1, 2)]
    integer :: inner(4) = [([(i*j, i = 1, 2)], j = 1, 2)]
    character(2) :: letters(3) = [(achar(64 + k) // "x", k = 1, 3)]
    real :: down(3) = [(real(l)/2, l = 6, 2, -2)]
    type(t) :: object = t(4, [(7*i, i = 1, 3)])
    integer :: matrix(2, 2) = reshape([(i, i = 1, 4)], [2, 2])
    integer :: from_common(2) = [(common_var, common_var = 1, 2)]
    integer :: from_equivalence(2) = [(second, second = 1, 2)]
    integer :: from_target(2) = [(tgt, tgt = 1, 2)]
    integer, pointer :: p

    p => tgt
    if (i /= -5) error stop 1
    if (j /= -6) error stop 2
    if (k /= -7) error stop 3
    if (l /= -8) error stop 4
    if (first /= -9 .or. second /= -9) error stop 5
    if (p /= -10) error stop 6
    common_var = -11
    call check_host()

    if (any(squares /= [1, 4, 9])) error stop 10
    if (any(saved /= [2, 3, 4])) error stop 11
    if (any(constant /= [3, 6, 9])) error stop 12
    if (any(triangle /= [11, 21, 22, 31, 32, 33])) error stop 13
    if (any(twice /= [1, 2, 10, 20])) error stop 14
    if (any(inner /= [1, 2, 2, 4])) error stop 15
    if (any(letters /= ["Ax", "Bx", "Cx"])) error stop 16
    if (any(abs(down - [3.0, 2.0, 1.0]) > 1e-6)) error stop 17
    if (object%n /= 4 .or. any(object%a /= [7, 14, 21])) error stop 18
    if (any(matrix(:, 1) /= [1, 2]) .or. any(matrix(:, 2) /= [3, 4])) error stop 19
    if (any(from_common /= [1, 2])) error stop 20
    if (any(from_equivalence /= [1, 2])) error stop 21
    if (any(from_target /= [1, 2])) error stop 22

    do i = 1, 2
        squares(i) = i
    end do
    if (any(squares /= [1, 2, 9])) error stop 23
    print *, "ok"
contains
    subroutine check_host()
        if (i /= -5 .or. k /= -7) error stop 7
        if (any(squares /= [1, 4, 9])) error stop 8
    end subroutine
end program
