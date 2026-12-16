module modules_trailing_private_01_m1
    implicit none
    integer, parameter :: dp = kind(0.0d0)
    integer :: hidden_var = 10
    integer, public, parameter :: pub_const = 42
    integer, public :: pub_var = 5
    integer, parameter :: pub_after = 99
    type :: hidden_type
        integer :: a = 1
    end type hidden_type
    type, public :: pub_type
        integer :: x = 7
    end type pub_type
    enum, bind(c)
        enumerator :: e_hidden = 3
    end enum
    interface
        integer function ext_hidden()
        end function ext_hidden
    end interface
    private
    public :: pub_after, get_hidden
contains
    integer function get_hidden()
        get_hidden = dp + hidden_var + e_hidden
    end function get_hidden
end module modules_trailing_private_01_m1

module modules_trailing_private_01_m2
    use modules_trailing_private_01_m1
    implicit none
    ! All of these were declared before `private` in m1 and must not be imported
    integer, parameter :: dp = 123
    integer :: hidden_var = 20
    type :: hidden_type
        integer :: b = 2
    end type hidden_type
    integer, parameter :: e_hidden = 30
    integer, parameter :: ext_hidden = 40
    integer :: explicit_priv = 77
    private :: explicit_priv
    integer, parameter :: default_pub_in_m2 = 88
end module modules_trailing_private_01_m2

program modules_trailing_private_01
    use modules_trailing_private_01_m1
    use modules_trailing_private_01_m2, only: m2_dp => dp, m2_var => hidden_var, &
        m2_e => e_hidden, m2_ext => ext_hidden, default_pub_in_m2
    implicit none
    integer, parameter :: dp = kind(0.0d0)
    integer :: explicit_priv
    type(pub_type) :: pt

    explicit_priv = 55
    if (dp /= kind(0.0d0)) error stop 1
    if (pub_const /= 42) error stop 2
    if (pub_var /= 5) error stop 3
    if (pub_after /= 99) error stop 4
    if (pt%x /= 7) error stop 5
    if (get_hidden() /= kind(0.0d0) + 10 + 3) error stop 6
    if (m2_dp /= 123) error stop 7
    if (m2_var /= 20) error stop 8
    if (m2_e /= 30) error stop 9
    if (m2_ext /= 40) error stop 10
    if (explicit_priv /= 55) error stop 11
    if (default_pub_in_m2 /= 88) error stop 12
    print *, "ok"
end program modules_trailing_private_01
