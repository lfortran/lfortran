block data bd1
    implicit none
    integer :: x
    common /c1/ x
    data x /42/
end block data bd1

module block_data_05_mod
    implicit none
contains
    subroutine check_bd1()
        external bd1
        integer :: x
        common /c1/ x
        if (x /= 42) error stop
    end subroutine check_bd1
end module block_data_05_mod

program block_data_05
    use block_data_05_mod, only: check_bd1
    implicit none
    external bd1, bd2
    integer :: x, y
    common /c1/ x
    common /c2/ y

    call check_bd1()
    if (x /= 42) error stop
    if (y /= 99) error stop
end program block_data_05

block data bd2
    implicit none
    integer :: y
    common /c2/ y
    data y /99/
end block data bd2
