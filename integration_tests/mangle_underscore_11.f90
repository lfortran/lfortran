! Separate module procedures (1-level, 2-level, sibling calls, module procedure
! syntax) and same-named submodules under different parent modules with
! --mangle=all,underscore (#16168).
module mangle_underscore_11_ms
    implicit none
    interface
        module subroutine sepm(k)
            integer, intent(inout) :: k
        end subroutine
        module integer function sepf(k)
            integer, intent(in) :: k
        end function
        module subroutine sepm_proc(k)
            integer, intent(inout) :: k
        end subroutine
        module subroutine sepm_grand(k)
            integer, intent(inout) :: k
        end subroutine
        module subroutine call_sibling(k)
            integer, intent(inout) :: k
        end subroutine
    end interface
contains
    subroutine call_from_mod(k)
        integer, intent(inout) :: k
        call sepm(k)
    end subroutine
end module

submodule (mangle_underscore_11_ms) ss
    implicit none
    integer :: local_v = 10
    interface
        module subroutine sub2(k)
            integer, intent(inout) :: k
        end subroutine
    end interface
contains
    subroutine helper(k)
        integer, intent(inout) :: k
        k = k + local_v
    end subroutine

    module subroutine sepm(k)
        integer, intent(inout) :: k
        call helper(k)
        k = k + 1
    end subroutine

    module integer function sepf(k)
        integer, intent(in) :: k
        integer :: tmp
        tmp = k
        call sub2(tmp)
        sepf = tmp
    end function

    module procedure sepm_proc
        call helper(k)
        k = k + 2
    end procedure
end submodule

submodule (mangle_underscore_11_ms:ss) ss2
    implicit none
    integer :: grand_v = 100
contains
    module subroutine sub2(k)
        integer, intent(inout) :: k
        k = k + grand_v
    end subroutine

    module subroutine sepm_grand(k)
        integer, intent(inout) :: k
        k = k + grand_v + 5
    end subroutine
end submodule

submodule (mangle_underscore_11_ms) ss_sib
    implicit none
contains
    module subroutine call_sibling(k)
        integer, intent(inout) :: k
        call sepm(k)
        k = sepf(k)
    end subroutine
end submodule

module mangle_underscore_11_ma
    implicit none
    interface
        module integer function get_a()
        end function
    end interface
end module

submodule (mangle_underscore_11_ma) impl
    implicit none
    integer :: tag = 17
contains
    integer function helper()
        helper = tag + 1
    end function

    module integer function get_a()
        get_a = helper()
    end function
end submodule

module mangle_underscore_11_mb
    implicit none
    interface
        module integer function get_b()
        end function
    end interface
end module

submodule (mangle_underscore_11_mb) impl
    implicit none
    integer :: tag = 29
contains
    integer function helper()
        helper = tag + 2
    end function

    module integer function get_b()
        get_b = helper()
    end function
end submodule

program mangle_underscore_11
    use mangle_underscore_11_ms, only: sepm, sepf, sepm_proc, sepm_grand, &
        call_from_mod, call_sibling
    use mangle_underscore_11_ma, only: get_a
    use mangle_underscore_11_mb, only: get_b
    implicit none
    integer :: k

    k = 0
    call sepm(k)
    if (k /= 11) error stop 1

    call call_from_mod(k)
    if (k /= 22) error stop 2

    if (sepf(k) /= 122) error stop 3

    call sepm_proc(k)
    if (k /= 34) error stop 4

    call sepm_grand(k)
    if (k /= 139) error stop 5

    k = 1
    call call_sibling(k)
    if (k /= 112) error stop 6

    if (get_a() /= 18) error stop 7
    if (get_b() /= 31) error stop 8

    print *, k, get_a(), get_b()
end program
