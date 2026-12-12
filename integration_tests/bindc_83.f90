! A bind(c, name="exit") interface must reuse an existing @exit declaration
! emitted earlier in the LLVM module (e.g. by OPEN(NEWUNIT=) or ERROR STOP)
! rather than creating a duplicate @exit.1 declaration.
module mod_bindc_83
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
contains
    integer function scratch_roundtrip(val) result(out_val)
        integer, intent(in) :: val
        integer :: u
        open(newunit=u, status="scratch")
        write(u, *) val
        rewind(u)
        read(u, *) out_val
        close(u)
    end function scratch_roundtrip

    subroutine quit_first(code)
        integer, intent(in) :: code
        interface
            subroutine c_exit(status) bind(c, name="exit")
                import :: c_int
                implicit none
                integer(c_int), value :: status
            end subroutine c_exit
        end interface
        call c_exit(int(code, c_int))
    end subroutine quit_first

    subroutine quit_second(code)
        integer, intent(in) :: code
        interface
            subroutine c_exit_alt(status) bind(c, name="exit")
                import :: c_int
                implicit none
                integer(c_int), value :: status
            end subroutine c_exit_alt
        end interface
        call c_exit_alt(int(code, c_int))
    end subroutine quit_second
end module mod_bindc_83

program bindc_83
    use, intrinsic :: iso_c_binding, only: c_int
    use mod_bindc_83, only: scratch_roundtrip, quit_first, quit_second
    implicit none
    interface
        subroutine prog_exit(status) bind(c, name="exit")
            import :: c_int
            implicit none
            integer(c_int), value :: status
        end subroutine prog_exit
    end interface
    integer :: v
    v = scratch_roundtrip(42)
    if (v /= 42) error stop 1
    if (v == -1) call quit_second(1)
    if (v == -2) call prog_exit(2_c_int)
    call quit_first(0)
    error stop 3
end program bindc_83
