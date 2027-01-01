! Optional dummy procedures that have the same name but different interfaces
! in separately compiled files.
program monolithic_multi_file_05
    implicit none
    interface
        subroutine mmf05_wrap_real(n, x, select)
            integer, intent(out) :: n
            real, intent(in) :: x(:)
            interface
                logical function select(a, b)
                    real, intent(in) :: a, b
                end function select
            end interface
            optional :: select
        end subroutine mmf05_wrap_real

        subroutine mmf05_wrap_complex(n, x, select)
            integer, intent(out) :: n
            complex, intent(in) :: x(:)
            interface
                logical function select(a)
                    complex, intent(in) :: a
                end function select
            end interface
            optional :: select
        end subroutine mmf05_wrap_complex
    end interface
    integer :: n

    call mmf05_wrap_real(n, [1.0, 2.0, 1.5, 3.0], increasing)
    if (n /= 2) error stop 1
    call mmf05_wrap_real(n, [1.0, 2.0])
    if (n /= -1) error stop 2
    call mmf05_wrap_complex(n, [(1.0, 0.0), (0.0, 2.0), (3.0, 0.0), (4.0, 0.0)], on_real_axis)
    if (n /= 3) error stop 3
    call mmf05_wrap_complex(n, [(1.0, 0.0)])
    if (n /= -1) error stop 4

contains

    logical function increasing(a, b)
        real, intent(in) :: a, b
        increasing = a < b
    end function increasing

    logical function on_real_axis(a)
        complex, intent(in) :: a
        on_real_axis = aimag(a) == 0.0
    end function on_real_axis

end program monolithic_multi_file_05
