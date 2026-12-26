program transfer_section_mold_02
    ! Size of TRANSFER without SIZE for characters of kind 4: an element of
    ! SOURCE and of MOLD takes 4 bytes per character
    implicit none
    integer, parameter :: ck = selected_char_kind("ISO_10646")
    character(3,ck) :: a
    character(3,ck) :: list(2)
    character(:,ck), allocatable :: s
    character(2,ck) :: pairs(4)
    integer(4) :: h(8)
    integer(1) :: raw(12)

    ! constant length, whole array and section
    a = ck_"xyz"
    h = 0
    if (size(transfer(a, h)) /= 3) error stop 1
    if (size(transfer(a, h(2:3))) /= 3) error stop 2
    if (size(transfer(a, raw)) /= 12) error stop 3
    if (size(transfer(a, raw(5:6))) /= 12) error stop 4

    ! length known at run time
    s = ck_"hello"
    if (size(transfer(s, h)) /= 5) error stop 5
    if (size(transfer(s, h(7:8))) /= 5) error stop 6
    call check(a, 3)
    call check(s, 5)

    ! array SOURCE
    list = [ck_"abc", ck_"def"]
    if (size(transfer(list, h(1:1))) /= 6) error stop 7

    ! character MOLD
    if (size(transfer(list, pairs)) /= 3) error stop 8
    if (size(transfer(list, pairs(3:3))) /= 3) error stop 9
    if (size(transfer(h(1:4), pairs(3:3))) /= 2) error stop 10
    if (size(transfer(s, pairs(4:4))) /= 3) error stop 11
    print *, "ok"

contains

    subroutine check(t, n)
        character(*,ck), intent(in) :: t
        integer, intent(in) :: n
        integer(4) :: codes(n)
        if (size(transfer(t, codes)) /= n) error stop 12
        if (size(transfer(t, codes(2:2))) /= n) error stop 13
    end subroutine

end program
