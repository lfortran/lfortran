! `move_alloc` from and to an allocatable assumed-rank selector inside a
! `rank (N)` block.
module select_rank_move_alloc_01_m
    implicit none
contains
    subroutine take(a, b)
        integer, allocatable, intent(inout) :: a(..)
        integer, allocatable, intent(out) :: b(:)
        select rank (a)
        rank (1)
            call move_alloc(a, b)
        end select
    end subroutine

    subroutine give(a, b)
        real, allocatable, intent(inout) :: a(..)
        real, allocatable, intent(inout) :: b(:, :)
        select rank (a)
        rank (2)
            call move_alloc(b, a)
        end select
    end subroutine
end module

program select_rank_move_alloc_01
    use select_rank_move_alloc_01_m
    implicit none
    integer, allocatable :: x(:), y(:)
    real, allocatable :: r(:, :), q(:, :)

    allocate(x(3))
    x = 2
    call take(x, y)
    if (allocated(x)) error stop 1
    if (.not. allocated(y)) error stop 2
    if (size(y) /= 3) error stop 3
    if (any(y /= 2)) error stop 4

    allocate(q(2, 4))
    q = 1.25
    call give(r, q)
    if (allocated(q)) error stop 5
    if (.not. allocated(r)) error stop 6
    if (any(shape(r) /= [2, 4])) error stop 7
    if (any(r /= 1.25)) error stop 8

    print *, "ok"
end program
