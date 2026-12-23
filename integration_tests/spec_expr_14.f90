module spec_expr_14_mod
    implicit none
    character(len=32), allocatable :: mod_names(:)
contains
    subroutine analyze_dummy(names, expected_len)
        character(len=*), intent(in) :: names(:)
        integer, intent(in) :: expected_len
        integer :: i
        character(maxval((/(len_trim(names(i)), i=1, size(names(:)))/)) + 5) :: out(2)
        if (len(out) /= expected_len) error stop 1
        out(1) = "hello"
        out(2) = "world"
        if (trim(out(1)) /= "hello") error stop 2
        if (trim(out(2)) /= "world") error stop 3
    end subroutine

    subroutine analyze_module_alloc(expected_len)
        integer, intent(in) :: expected_len
        integer :: i
        character(maxval((/(len_trim(mod_names(i)), i=1, size(mod_names))/)) + 5) :: out(2)
        if (len(out) /= expected_len) error stop 4
        out(1) = "alpha"
        if (trim(out(1)) /= "alpha") error stop 5
    end subroutine

    subroutine analyze_parameter()
        character(len=16), parameter :: pnames(2) = ["abc             ", "defghi          "]
        integer :: i
        character(maxval((/(len_trim(pnames(i)), i=1, size(pnames))/)) + 5) :: out(2)
        if (len(out) /= 11) error stop 6
    end subroutine

    subroutine test_array_bound(n)
        integer, intent(in) :: n
        integer :: i
        integer :: arr(sum([(i, i=1, n)]))
        if (size(arr) /= n * (n + 1) / 2) error stop 7
        arr = 42
        if (sum(arr) /= 42 * (n * (n + 1) / 2)) error stop 8
    end subroutine

    subroutine test_shadowed_dummy(i, n)
        integer, intent(in) :: i, n
        integer :: arr(sum([(i, i=1, n)]))
        if (size(arr) /= n * (n + 1) / 2) error stop 9
        if (i /= 99) error stop 10
    end subroutine

    function calc_len(names) result(r)
        character(len=*), intent(in) :: names(:)
        integer :: r, i
        character(maxval((/(len_trim(names(i)), i=1, size(names))/)) + 3) :: tmp
        tmp = "ok"
        if (trim(tmp) /= "ok") error stop 11
        r = len(tmp)
    end function

    subroutine test_assumed_rank_ubound(c, expected_max)
        real, intent(in) :: c(..)
        integer, intent(in) :: expected_max
        integer :: b(maxval(ubound(c)))
        if (size(b) /= expected_max) error stop 12
    end subroutine

    subroutine test_block(names, n, expected_len)
        character(len=*), intent(in) :: names(:)
        integer, intent(in) :: n, expected_len
        block
            integer :: i
            character(maxval((/(len_trim(names(i)), i=1, size(names))/)) + 5) :: bstr
            integer :: barr(sum([(i, i=1, n)]))
            if (len(bstr) /= expected_len) error stop 13
            if (size(barr) /= n * (n + 1) / 2) error stop 14
        end block
    end subroutine
end module

program spec_expr_14
    use spec_expr_14_mod
    implicit none
    character(len=20) :: names(3)
    real :: mat(3, 5)

    names(1) = "rho"
    names(2) = "momentum_x"
    names(3) = "energy"
    call analyze_dummy(names, 15)

    allocate(mod_names(2))
    mod_names(1) = "u"
    mod_names(2) = "pressure"
    call analyze_module_alloc(13)
    deallocate(mod_names)

    call analyze_parameter()
    call test_array_bound(4)
    call test_shadowed_dummy(99, 5)

    if (calc_len(names) /= 13) error stop 15

    mat = 0.0
    call test_assumed_rank_ubound(mat, 5)
    call test_block(names, 4, 15)
    print *, "ok"
end program
