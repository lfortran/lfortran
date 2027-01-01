module spread_named_copies_01_sizes
    implicit none
    integer, parameter :: ncopy = 3
end module spread_named_copies_01_sizes

module spread_named_copies_01_work
    use spread_named_copies_01_sizes
    implicit none
contains
    subroutine totals(from_scalar, from_array)
        real, intent(out) :: from_scalar(:), from_array(:,:)
        from_scalar = spread(2.0, 1, ncopy)
        from_array = spread([1.0, 5.0], 1, ncopy)
    end subroutine totals
end module spread_named_copies_01_work
