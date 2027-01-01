module mmf05_mod
    implicit none
    interface
        subroutine mmf05_count_real(n, x, select)
            integer, intent(out) :: n
            real, intent(in) :: x(:)
            interface
                logical function select(a, b)
                    real, intent(in) :: a, b
                end function select
            end interface
            optional :: select
        end subroutine mmf05_count_real

        subroutine mmf05_count_complex(n, x, select)
            integer, intent(out) :: n
            complex, intent(in) :: x(:)
            interface
                logical function select(a)
                    complex, intent(in) :: a
                end function select
            end interface
            optional :: select
        end subroutine mmf05_count_complex
    end interface
end module mmf05_mod
