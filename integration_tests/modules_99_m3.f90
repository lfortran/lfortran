module modules_99_m3
    ! Calls the procedures of modules_99_m1 with arguments known at run time
    ! only, which evaluates their declarations here.
    use modules_99_m1, only: trimmed, ones, fill
    implicit none
contains
    integer function total(s)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: t
        allocate(character(len=len_trim(s)) :: t)
        call fill(s, t)
        if (t /= repeat("x", len_trim(s))) error stop
        total = len(trimmed(s)) + sum(ones(s)) + len(t)
    end function
end module
