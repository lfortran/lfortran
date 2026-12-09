! Edge cases for same-file externals named like intrinsics (#19472):
! 1. `procedure(dsin)` / `procedure(dble)` in a module whose interface block is
!    declared later in the module, alongside same-file externals of the same
!    names.
! 2. Nested BLOCK scoping between host INTRINSIC and inner INTERFACE for
!    intrinsic subroutines (`mvbits`) in both nesting orders.
! 3. Top-level external procedure with an intrinsic-named ENTRY (`sign`) must
!    not collide with an unrelated module procedure of the same name.
! 4. Legacy `call flush(...)` extension intrinsic subroutine is not shadowed
!    by an undeclared same-file external `subroutine flush`.

integer function dsin(i)
    implicit none
    integer, intent(in) :: i
    dsin = i + 41
end function dsin

integer function dble(i)
    implicit none
    integer, intent(in) :: i
    dble = i * 10
end function dble

subroutine mvbits(a)
    implicit none
    integer, intent(inout) :: a
    a = a + 100
end subroutine mvbits

subroutine external_45_entry_host()
    implicit none
    integer :: i
    return
entry sign(i)
    i = i + 1
end subroutine external_45_entry_host

subroutine flush(a)
    implicit none
    integer, intent(inout) :: a
    a = a + 100
end subroutine flush

module external_45_m_iface
    implicit none
    procedure(dsin), pointer :: f_dsin
    procedure(dble), pointer :: f_dble
    interface
        integer function dsin(i)
            integer, intent(in) :: i
        end function dsin
        integer function dble(i)
            integer, intent(in) :: i
        end function dble
    end interface
end module external_45_m_iface

module external_45_m_entry
    implicit none
contains
    real(8) function external_45_entry_host(x)
        real(8), intent(in) :: x
        external_45_entry_host = sign(x, -1.0d0)
    end function external_45_entry_host

    subroutine do_flush()
        call flush(6)
    end subroutine do_flush
end module external_45_m_entry

module external_45_m_nesting
    implicit none
contains
    subroutine outer_intrinsic_inner_interface()
        intrinsic :: mvbits
        call inner()
    contains
        subroutine inner()
            interface
                subroutine mvbits(a)
                    integer, intent(inout) :: a
                end subroutine mvbits
            end interface
            block
                integer :: x
                x = 5
                call mvbits(x)
                if (x /= 105) error stop 10
            end block
        end subroutine inner
    end subroutine outer_intrinsic_inner_interface

    subroutine outer_interface_inner_intrinsic()
        interface
            subroutine mvbits(a)
                integer, intent(inout) :: a
            end subroutine mvbits
        end interface
        call inner()
    contains
        subroutine inner()
            intrinsic :: mvbits
            block
                integer :: bits
                bits = 0
                call mvbits(15, 0, 2, bits, 1)
                if (bits /= 6) error stop 11
            end block
        end subroutine inner
    end subroutine outer_interface_inner_intrinsic
end module external_45_m_nesting

program external_45
    use external_45_m_iface, only: f_dsin, f_dble, dsin_ext => dsin, dble_ext => dble
    use external_45_m_entry, only: external_45_entry_host, do_flush
    use external_45_m_nesting, only: outer_intrinsic_inner_interface, &
        outer_interface_inner_intrinsic
    implicit none
    interface
        subroutine flush(a)
            integer, intent(inout) :: a
        end subroutine flush
    end interface
    integer :: x

    f_dsin => dsin_ext
    if (f_dsin(5) /= 46) error stop 1

    f_dble => dble_ext
    if (f_dble(5) /= 50) error stop 2

    call outer_intrinsic_inner_interface()
    call outer_interface_inner_intrinsic()

    if (abs(external_45_entry_host(3.0d0) - (-3.0d0)) > 1.0d-12) error stop 3

    call do_flush()
    x = 5
    call flush(x)
    if (x /= 105) error stop 4

    print *, "ok"
end program external_45
