! ALLOCATE with SOURCE= a function reference whose explicit-shape result
! extent depends on a dummy argument (issue #22042).

module allocate_source_function_03_mod
    implicit none
    integer :: mod_calls = 0
contains
    function mod_f(n) result(r)
        integer, intent(in) :: n
        real :: r(3, n)
        mod_calls = mod_calls + 1
        r = real(n)
    end function

    function mod_f_first(n) result(r)
        integer, intent(in) :: n
        real :: r(n, 3)
        mod_calls = mod_calls + 1
        r = real(n + 1)
    end function

    function mod_f_both(n) result(r)
        integer, intent(in) :: n
        real :: r(n, n)
        mod_calls = mod_calls + 1
        r = real(n + 2)
    end function

    function mod_str_f(n) result(r)
        integer, intent(in) :: n
        character(len=n) :: r(2)
        mod_calls = mod_calls + 1
        r(1) = repeat('a', n)
        r(2) = repeat('b', n)
    end function
end module

program allocate_source_function_03
    use allocate_source_function_03_mod
    implicit none
    real, allocatable :: c(:, :), d(:, :)
    character(len=:), allocatable :: s(:)
    integer :: n, local_calls

    local_calls = 0
    n = 2
    allocate(c, source=f(n))
    if (local_calls /= 1) error stop 1
    if (any(shape(c) /= [3, 2])) error stop 2
    if (abs(sum(c) - 12.0) > 1.0e-6) error stop 3
    deallocate(c)

    ! Parenthesized function reference
    allocate(c, source=(f(n)))
    if (local_calls /= 2) error stop 4
    if (any(shape(c) /= [3, 2])) error stop 5
    if (abs(sum(c) - 12.0) > 1.0e-6) error stop 6
    deallocate(c)

    ! Module functions with different dependent dimensions
    mod_calls = 0
    allocate(c, source=mod_f(n))
    if (mod_calls /= 1) error stop 7
    if (any(shape(c) /= [3, 2])) error stop 8
    if (abs(sum(c) - 12.0) > 1.0e-6) error stop 9
    deallocate(c)

    allocate(c, source=mod_f_first(n))
    if (mod_calls /= 2) error stop 10
    if (any(shape(c) /= [2, 3])) error stop 11
    if (abs(sum(c) - 18.0) > 1.0e-6) error stop 12
    deallocate(c)

    allocate(c, source=mod_f_both(n))
    if (mod_calls /= 3) error stop 13
    if (any(shape(c) /= [2, 2])) error stop 14
    if (abs(sum(c) - 16.0) > 1.0e-6) error stop 15
    deallocate(c)

    ! Multiple objects in one ALLOCATE statement (evaluated once)
    mod_calls = 0
    allocate(c, d, source=mod_f(3))
    if (mod_calls /= 1) error stop 16
    if (any(shape(c) /= [3, 3])) error stop 17
    if (any(shape(d) /= [3, 3])) error stop 18
    if (abs(sum(c) - 27.0) > 1.0e-6) error stop 19
    if (abs(sum(d) - 27.0) > 1.0e-6) error stop 20
    deallocate(c, d)

    ! Extent changing across loop iterations
    mod_calls = 0
    do n = 1, 4
        allocate(c, source=mod_f(n))
        if (any(shape(c) /= [3, n])) error stop 21
        if (abs(sum(c) - real(3 * n * n)) > 1.0e-6) error stop 22
        deallocate(c)
    end do
    if (mod_calls /= 4) error stop 23

    ! Non-constant character length on explicit-shape array result
    mod_calls = 0
    do n = 1, 3
        allocate(s, source=mod_str_f(n))
        if (size(s) /= 2) error stop 24
        if (len(s) /= n) error stop 25
        if (s(1) /= repeat('a', n)) error stop 26
        if (s(2) /= repeat('b', n)) error stop 27
        deallocate(s)
    end do
    if (mod_calls /= 3) error stop 28

    print *, "ok"
contains
    function f(n) result(r)
        integer, intent(in) :: n
        real :: r(3, n)
        local_calls = local_calls + 1
        r = real(n)
    end function
end program
