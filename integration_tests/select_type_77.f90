module select_type_77_mod
    implicit none
contains
    subroutine set_char_var(val, src)
        class(*), intent(inout) :: val
        character(len=*), intent(in) :: src
        select type (val)
        type is (character(len=*))
            val = src
        class default
            error stop
        end select
    end subroutine set_char_var

    subroutine set_char_local(val)
        class(*), intent(inout) :: val
        character(len=5) :: s
        s = "hello"
        select type (val)
        type is (character(len=*))
            val = s
        class default
            error stop
        end select
    end subroutine set_char_local

    subroutine set_char_alloc(val)
        class(*), intent(inout) :: val
        character(len=:), allocatable :: a
        a = "world"
        select type (v => val)
        type is (character(len=*))
            v = a
        class default
            error stop
        end select
    end subroutine set_char_alloc

    subroutine set_char_expr(val, prefix)
        class(*), intent(inout) :: val
        character(len=*), intent(in) :: prefix
        select type (val)
        type is (character(len=*))
            val = trim(prefix) // "!"
        class default
            error stop
        end select
    end subroutine set_char_expr
end module select_type_77_mod

program select_type_77
    use select_type_77_mod
    implicit none
    character(len=5) :: s5
    character(len=10) :: s10
    character(len=3) :: s3

    ! Local fixed-length character variable -> exact length
    s5 = ""
    call set_char_local(s5)
    if (s5 /= "hello") error stop

    ! Assumed-length dummy -> shorter source (space-padded)
    s10 = "xxxxxxxxxx"
    call set_char_var(s10, "hi")
    if (s10 /= "hi        ") error stop

    ! Assumed-length dummy -> longer source (truncated)
    s3 = ""
    call set_char_var(s3, "hello")
    if (s3 /= "hel") error stop

    ! Allocatable character variable with associate name
    s5 = ""
    call set_char_alloc(s5)
    if (s5 /= "world") error stop

    ! String concatenation expression
    s10 = ""
    call set_char_expr(s10, "ok  ")
    if (s10 /= "ok!       ") error stop

    print *, "ok"
end program select_type_77
