subroutine external_45_total(s)
    use external_45_n, only: entries
    implicit none
    integer, intent(out) :: s
    if (entries(4)%name /= "en") error stop
    s = sum(entries%val)
end subroutine external_45_total
