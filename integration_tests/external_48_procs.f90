subroutine external_48_fill(res)
    use external_48_mod, only: box_g, lbox_g, cg
    implicit none
    integer, intent(out) :: res
    integer, allocatable, save :: saved_buf(:)

    allocate(box_g%x)
    box_g%x = 11
    if (lbox_g%tag /= "init") error stop 1
    lbox_g%tag = "done"
    allocate(lbox_g%val)
    lbox_g%val = 22

    cg%a = [1, 2, 3, 4]

    if (.not. allocated(saved_buf)) then
        allocate(saved_buf(3))
        saved_buf = [5, 6, 7]
    end if

    if (lbox_g%tag /= "done") error stop 2
    res = box_g%x + lbox_g%val + sum(saved_buf)
end subroutine external_48_fill
