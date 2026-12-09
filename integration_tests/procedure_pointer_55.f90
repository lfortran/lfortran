module procedure_pointer_55_mod
    implicit none
    abstract interface
        function absf(s) result(r)
            character(len=*), intent(in) :: s
            character(len=len(adjustl(s))) :: r
        end function
    end interface
    interface gen_helper
        module procedure helper_str
    end interface
    procedure(absf), pointer :: pp => null()
    procedure(mod_f), pointer :: pp_mod => null()
    procedure(mod_gen_f), pointer :: pp_gen => null()
contains
    pure function helper_str(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len(s)) :: r
        r = adjustl(s)
    end function

    function mod_f(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len(helper_str(s))) :: r
        r = helper_str(s)
    end function

    function mod_gen_f(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len(gen_helper(s))) :: r
        r = gen_helper(s)
    end function
end module

program procedure_pointer_55
    use procedure_pointer_55_mod
    implicit none
    type :: local_box
        character(len=3) :: s
    end type
    procedure(absf), pointer :: local_pp => null()
    type(local_box) :: box

    pp => f
    if (pp(" qq") /= "qq ") error stop
    if (len(pp(" qq")) /= 3) error stop

    pp_mod => mod_f
    if (pp_mod(" ab") /= "ab ") error stop
    if (len(pp_mod(" ab")) /= 3) error stop

    pp_gen => mod_gen_f
    if (pp_gen(" cd") /= "cd ") error stop
    if (len(pp_gen(" cd")) /= 3) error stop

    local_pp => f
    if (local_pp("  x") /= "x  ") error stop
    if (len(local_pp("  x")) /= 3) error stop

    box%s = " ef"
    if (inner(box) /= "ef") error stop
    if (len(inner(box)) /= 2) error stop
contains
    function f(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len(adjustl(s))) :: r
        r = adjustl(s)
    end function

    function inner(b) result(r)
        type(local_box), intent(in) :: b
        character(len=len_trim(adjustl(b%s))) :: r
        r = trim(adjustl(b%s))
    end function
end program
