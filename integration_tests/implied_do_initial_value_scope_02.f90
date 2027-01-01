! The variable of an implied do loop in the initial value of a variable of a
! module or submodule has the loop as its scope
module implied_do_initial_value_scope_02_a
    implicit none
    integer :: i = -8, j = -7
    integer :: a(4) = [([(i*j, i = 1, 2)], j = 1, 2)]
    integer :: ra(2, 2) = reshape([([(i*j, i = 1, 2)], j = 1, 2)], [2, 2])
    interface
        module subroutine check_submodule()
        end subroutine
    end interface
end module

module implied_do_initial_value_scope_02_b
    implicit none
    integer :: i = -18, j = -17
    integer :: b(4) = [([(i + j, i = 1, 2)], j = 1, 2)]
    integer, parameter :: c(3) = [(2*i, i = 1, 3)]
end module

module implied_do_initial_value_scope_02_c
    use implied_do_initial_value_scope_02_a
    implicit none
    ! The variables of the loops are those of the used module
    integer :: d(4) = [([(i - j, i = 1, 2)], j = 1, 2)]
end module

submodule (implied_do_initial_value_scope_02_a) implied_do_initial_value_scope_02_s
    implicit none
    integer :: k = -3
    integer :: s(4) = [([(10*k + j, k = 1, 2)], j = 1, 2)]
contains
    module subroutine check_submodule()
        if (any(s /= [11, 21, 12, 22])) error stop 1
        if (i /= -8 .or. j /= -7 .or. k /= -3) error stop 2
    end subroutine
end submodule

program implied_do_initial_value_scope_02
    use implied_do_initial_value_scope_02_a, ia => i, ja => j
    use implied_do_initial_value_scope_02_b, ib => i, jb => j
    use implied_do_initial_value_scope_02_c, only: d
    implicit none
    integer :: i = 5
    integer :: e(4) = [([(i*ja, i = 1, 2)], ja = 1, 2)]
    call check_submodule()
    if (ia /= -8 .or. ja /= -7) error stop 3
    if (ib /= -18 .or. jb /= -17) error stop 4
    if (i /= 5) error stop 5
    if (any(a /= [1, 2, 2, 4])) error stop 6
    if (any(ra(:, 1) /= [1, 2]) .or. any(ra(:, 2) /= [2, 4])) error stop 7
    if (any(b /= [2, 3, 3, 4])) error stop 8
    if (any(c /= [2, 4, 6])) error stop 9
    if (any(d /= [0, 1, -1, 0])) error stop 10
    if (any(e /= [1, 2, 2, 4])) error stop 11
    print *, "ok"
end program
