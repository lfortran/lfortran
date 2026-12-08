module string_fixed_len_assign_01_mod
    implicit none
    character(len=10) :: mod_s
    character(len=10), save :: mod_saved
contains
    subroutine set_short(x)
        character(len=*), intent(inout) :: x
        x = "ab"
    end subroutine

    subroutine get_name(x)
        character(len=*), intent(out) :: x
        x = "ab"
    end subroutine

    function make_short() result(r)
        character(len=5) :: r
        r = "xy"
    end function
end module

program string_fixed_len_assign_01
    ! A value assigned to a fixed-length character variable is blank-padded
    ! or truncated to the variable's length, and comparisons blank-pad the
    ! shorter operand.
    use string_fixed_len_assign_01_mod, only: mod_s, mod_saved, set_short, get_name, make_short
    implicit none
    character(len=10) :: a
    character(len=3) :: b
    character(len=8) :: c = "init"
    character(len=2) :: d = "toolong"
    character(len=10) :: e
    a = "hello"
    print *, "[", a, "]"
    if (len(a) /= 10) error stop
    if (a /= "hello") error stop
    if (a /= "hello     ") error stop
    if (.not. (a == "hello")) error stop
    if (a < "hello") error stop
    if (.not. (a < "hellp")) error stop
    b = "truncated"
    if (len(b) /= 3) error stop
    if (b /= "tru") error stop
    if (len(c) /= 8) error stop
    if (c /= "init") error stop
    if (len(d) /= 2) error stop
    if (d /= "to") error stop
    call set_short(a)
    if (len(a) /= 10) error stop
    if (a /= "ab") error stop
    call get_name(e)
    if (len(e) /= 10) error stop
    if (e /= "ab") error stop
    call get_name(mod_s)
    if (len(mod_s) /= 10) error stop
    if (mod_s /= "ab") error stop
    call get_name(mod_saved)
    if (len(mod_saved) /= 10) error stop
    if (mod_saved /= "ab") error stop
    block
        character(len=10) :: blk_s
        call get_name(blk_s)
        if (len(blk_s) /= 10) error stop
        if (blk_s /= "ab") error stop
    end block
    if (len(make_short()) /= 5) error stop
    if (make_short() /= "xy") error stop
    select case (c)
    case ("init")
    case default
        error stop
    end select
    select case (b)
    case ("a":"tru")
    case default
        error stop
    end select
    print *, "ok"
end program
