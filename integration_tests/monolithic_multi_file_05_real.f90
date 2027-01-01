subroutine mmf05_count_real(n, x, select)
    implicit none
    integer, intent(out) :: n
    real, intent(in) :: x(:)
    interface
        logical function select(a, b)
            real, intent(in) :: a, b
        end function select
    end interface
    optional :: select
    integer :: i
    n = -1
    if (.not. present(select)) return
    n = 0
    do i = 1, size(x) - 1
        if (select(x(i), x(i+1))) n = n + 1
    end do
end subroutine mmf05_count_real

subroutine mmf05_wrap_real(n, x, select)
    use mmf05_mod, only: mmf05_count_real
    implicit none
    integer, intent(out) :: n
    real, intent(in) :: x(:)
    interface
        logical function select(a, b)
            real, intent(in) :: a, b
        end function select
    end interface
    optional :: select
    call mmf05_count_real(n, x, select)
end subroutine mmf05_wrap_real
