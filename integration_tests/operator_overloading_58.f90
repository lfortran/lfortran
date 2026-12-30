module operator_overloading_58_mod
    implicit none

    type :: t_string
        character(len=:), allocatable :: c
    end type t_string

    interface assignment(=)
        module procedure assign_char_to_string
    end interface assignment(=)

    integer :: call_count = 0

contains

    elemental subroutine assign_char_to_string(s, c)
        type(t_string), intent(inout) :: s
        character(len=*), intent(in) :: c
        s%c = c
    end subroutine assign_char_to_string

    function get_str() result(r)
        character(len=:), allocatable :: r
        call_count = call_count + 1
        r = "air"
    end function get_str

    function next_token(pos) result(r)
        integer, intent(inout) :: pos
        character(len=:), allocatable :: r
        pos = pos + 1
        if (pos == 1) then
            r = "first"
        else if (pos == 2) then
            r = "second"
        else
            r = "other"
        end if
    end function next_token

end module operator_overloading_58_mod

program operator_overloading_58
    use operator_overloading_58_mod
    implicit none

    type(t_string) :: label
    integer :: pos

    ! Direct call returning allocatable deferred-length character
    label = get_str()
    if (call_count /= 1) error stop 1
    if (label%c /= "air") error stop 2

    ! Compound expression containing allocatable string function call
    label = get_str() // "!"
    if (call_count /= 2) error stop 3
    if (label%c /= "air!") error stop 4

    ! Stateful function call must be evaluated exactly once
    pos = 0
    label = next_token(pos)
    if (pos /= 1) error stop 5
    if (label%c /= "first") error stop 6

    label = next_token(pos)
    if (pos /= 2) error stop 7
    if (label%c /= "second") error stop 8

    print *, "ok"
end program operator_overloading_58
