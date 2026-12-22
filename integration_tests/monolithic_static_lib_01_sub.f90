subroutine msl01_run(delta, res)
    use msl01_mod, only: bump, get_acc
    implicit none
    integer, intent(in) :: delta
    integer, intent(out) :: res
    call bump(delta)
    res = get_acc()
end subroutine msl01_run
