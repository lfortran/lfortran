! ANY and other reductions of an elemental function of a vector subscripted
! array in an ASSOCIATE construct of a contained procedure.
module associate_temporary_name_01_mod
    implicit none
    type :: group_t
        integer, allocatable :: member(:)
        integer :: pair(2) = 0
    end type
contains

    elemental logical function is_heavy(weight)
        integer, intent(in) :: weight
        is_heavy = weight > 50
    end function

    elemental integer function twice(weight)
        integer, intent(in) :: weight
        twice = 2*weight
    end function

    subroutine count_groups(groups, weights, n_any, n_all, total, n_pair)
        type(group_t), intent(in) :: groups(:)
        integer, intent(in) :: weights(:)
        integer, intent(out) :: n_any, n_all, total, n_pair
        n_any = 0
        n_all = 0
        n_pair = 0
        total = 0
        call loop
    contains
        subroutine loop
            integer :: k
            do k = 1, size(groups)
                associate (g => groups(k))
                    if (any(is_heavy(weights(g%member)))) n_any = n_any + 1
                    if (all(is_heavy(weights(g%member)))) n_all = n_all + 1
                    if (any(is_heavy(weights(g%pair)))) n_pair = n_pair + 1
                    total = total + sum(twice(weights(g%member)))
                    associate (m => g%member)
                        if (count(is_heavy(weights(m))) > 2) error stop 1
                        if (any(is_heavy(weights(m)) .and. m > 4)) error stop 2
                    end associate
                end associate
            end do
        end subroutine
    end subroutine

    ! The same in a BLOCK construct with a nested ASSOCIATE construct
    integer function count_nested(groups, weights) result(n)
        type(group_t), intent(in) :: groups(:)
        integer, intent(in) :: weights(:)
        n = 0
        call loop
    contains
        subroutine loop
            integer :: k
            do k = 1, size(groups)
                associate (g => groups(k))
                    block
                        logical :: found
                        found = any(is_heavy(weights(g%member)))
                        if (found) n = n + 1
                        associate (m => g%member)
                            if (any(is_heavy(weights(m)))) n = n + 10
                        end associate
                        if (any(is_heavy(weights(g%member)))) n = n + 100
                    end block
                    if (any(is_heavy(weights(g%member)))) n = n + 1000
                end associate
            end do
        end subroutine
    end function

    ! The same in a SELECT TYPE construct
    integer function count_first(groups, weights) result(n)
        class(group_t), intent(in) :: groups(:)
        integer, intent(in) :: weights(:)
        n = 0
        select type (groups)
        type is (group_t)
            associate (g => groups(1))
                if (any(is_heavy(weights(g%member)))) n = n + 1
                if (any(is_heavy(weights(g%member)) .and. g%member > 1)) n = n + 10
            end associate
        end select
    end function

    ! The same in the body of a DO CONCURRENT loop
    subroutine mark_groups(groups, weights, mark)
        type(group_t), intent(in) :: groups(:)
        integer, intent(in) :: weights(:)
        integer, intent(out) :: mark(:)
        mark = 0
        call loop
    contains
        subroutine loop
            integer :: k
            do concurrent (k = 1:size(groups))
                associate (g => groups(k))
                    if (any(is_heavy(weights(g%member)))) mark(k) = k
                end associate
            end do
        end subroutine
    end subroutine

end module

program associate_temporary_name_01
    use associate_temporary_name_01_mod
    implicit none
    type(group_t) :: groups(3)
    integer :: n_any, n_all, total, n_pair, mark(3)

    allocate(groups(1)%member(3), groups(2)%member(1), groups(3)%member(2))
    groups(1)%member = [1, 2, 3]
    groups(2)%member = [4]
    groups(3)%member = [1, 3]
    groups(1)%pair = [1, 2]
    groups(2)%pair = [2, 4]
    groups(3)%pair = [4, 4]
    call count_groups(groups, [60, 10, 70, 20], n_any, n_all, total, n_pair)
    if (n_any /= 2) error stop 3
    if (n_all /= 1) error stop 4
    if (total /= 2*(140 + 20 + 130)) error stop 5
    if (n_pair /= 1) error stop 6
    if (count_nested(groups, [60, 10, 70, 20]) /= 2222) error stop 7
    if (count_first(groups, [60, 10, 70, 20]) /= 11) error stop 8
    call mark_groups(groups, [60, 10, 70, 20], mark)
    if (any(mark /= [1, 0, 3])) error stop 9
    print *, "ok"
end program
