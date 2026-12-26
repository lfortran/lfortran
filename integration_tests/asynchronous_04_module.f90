module asynchronous_04_module
implicit none
private
public :: async04_send_init, async04_receive_init, async04_transfer

! External procedures whose dummy arguments are not ASYNCHRONOUS
interface
    subroutine async04_send_init(buffer, n)
    integer, intent(in) :: buffer(*)
    integer, intent(in) :: n
    end subroutine

    subroutine async04_receive_init(buffer, n)
    integer, intent(inout) :: buffer(*)
    integer, intent(in) :: n
    end subroutine

    subroutine async04_transfer()
    end subroutine
end interface

end module
