module external_44_m
    use external_44_n, only: k
    implicit none
    integer :: m = 4
end module external_44_m

subroutine external_44_show(s)
    use external_44_n, only: pt, twice
    implicit none
    integer, intent(out) :: s
    s = twice(pt)
end subroutine external_44_show

subroutine external_44_sum(s)
    use external_44_m, only: m, k
    implicit none
    integer, intent(out) :: s
    s = m + k
end subroutine external_44_sum
