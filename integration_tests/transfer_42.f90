module transfer_42_mod
    implicit none
contains
    subroutine transfer_42_len_n(s, n)
        integer, intent(in) :: n
        character(n), intent(in) :: s(2)
        integer(4) :: k(2)
        k = transfer(s, 0, 2)
        if (any(k /= [1751606885, 1818978921])) error stop 10
    end subroutine

    subroutine transfer_42_assumed(s, first)
        character(*), intent(in) :: s(:)
        integer(4), intent(in) :: first
        integer(4) :: k(2)
        k = transfer(s, 0, 2)
        if (k(1) /= first) error stop 11
    end subroutine
end module

program transfer_42
    use transfer_42_mod
    implicit none
    character(4) :: tags(3)
    character(4), allocatable :: atags(:)
    character(kind=4, len=1) :: wide(3)
    integer(4) :: nums(2)
    integer(1) :: bytes(6)
    real(4) :: r(2)

    tags = ["abcd", "efgh", "ijkl"]

    nums = transfer(tags, 0, 2)
    if (nums(1) /= 1684234849) error stop 1
    if (nums(2) /= 1751606885) error stop 2

    nums = transfer(tags, nums, 2)
    if (any(nums /= [1684234849, 1751606885])) error stop 3

    r = transfer(tags, 0.0, 2)
    if (any(transfer(r, 0, 2) /= [1684234849, 1751606885])) error stop 4

    bytes = transfer(tags, 0_1, 6)
    if (any(bytes /= [97, 98, 99, 100, 101, 102])) error stop 5

    nums = transfer(tags(2:3), 0, 2)
    if (any(nums /= [1751606885, 1818978921])) error stop 6

    allocate(atags(3))
    atags = tags
    nums = transfer(atags, 0, 2)
    if (any(nums /= [1684234849, 1751606885])) error stop 7

    wide = [4_"a", 4_"b", 4_"c"]
    nums = transfer(wide, 0, 2)
    if (any(nums /= [97, 98])) error stop 8

    call transfer_42_len_n(tags(2:), 4)
    call transfer_42_len_n([tags(2), tags(3), tags(1)], 4)
    call transfer_42_assumed(tags, 1684234849)
    call transfer_42_assumed(tags(2:3), 1751606885)
    print *, "OK"
end program
