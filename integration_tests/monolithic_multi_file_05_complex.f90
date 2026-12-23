subroutine mmf05_count_complex(n, x, select)
    implicit none
    integer, intent(out) :: n
    complex, intent(in) :: x(:)
    interface
        logical function select(a)
            complex, intent(in) :: a
        end function select
    end interface
    optional :: select
    integer :: i
    n = -1
    if (.not. present(select)) return
    n = 0
    do i = 1, size(x)
        if (select(x(i))) n = n + 1
    end do
end subroutine mmf05_count_complex

subroutine mmf05_wrap_complex(n, x, select)
    use mmf05_mod, only: mmf05_count_complex
    implicit none
    integer, intent(out) :: n
    complex, intent(in) :: x(:)
    interface
        logical function select(a)
            complex, intent(in) :: a
        end function select
    end interface
    optional :: select
    call mmf05_count_complex(n, x, select)
end subroutine mmf05_wrap_complex
