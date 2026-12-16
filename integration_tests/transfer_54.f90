! `transfer(array_source, scalar_mold)` inside array expressions, broadcasts,
! aliasing assignments, reductions, `where`, and `allocate(..., source=...)` (#16259).
program transfer_54
    implicit none

    real :: v(4), u(4), w(4), s
    real, allocatable :: alloc_w(:)
    integer :: iv(4), iw(4), int_bits(2)
    character(len=:), allocatable :: mold_str
    character(len=4) :: char_out(2)

    ! 1. Array expression with transfer(v, 1.0)
    v = [1.0, 2.0, 3.0, 4.0]
    w = v + transfer(v, 1.0)
    if (any(w /= [2.0, 3.0, 4.0, 5.0])) error stop 1

    ! 2. Direct scalar-to-array broadcast of transfer(v, 1.0)
    w = transfer(v, 1.0)
    if (any(w /= [1.0, 1.0, 1.0, 1.0])) error stop 2

    ! 3. In-place aliasing: target is also the transfer source
    v = [1.0, 2.0, 3.0, 4.0]
    v = v + transfer(v, 1.0)
    if (any(v /= [2.0, 3.0, 4.0, 5.0])) error stop 3

    v = [1.0, 2.0, 3.0, 4.0]
    v = [10.0, 20.0, 30.0, 40.0] + transfer(v, 1.0)
    if (any(v /= [11.0, 21.0, 31.0, 41.0])) error stop 4

    v = [1.0, 2.0, 3.0, 4.0]
    v = transfer(v, 1.0)
    if (any(v /= [1.0, 1.0, 1.0, 1.0])) error stop 5

    ! 4. Integer array expression
    iv = [10, 20, 30, 40]
    iw = iv + transfer(iv, 1)
    if (any(iw /= [20, 30, 40, 50])) error stop 6

    ! 5. Different array variable as source
    v = [1.0, 2.0, 3.0, 4.0]
    u = [5.0, 6.0, 7.0, 8.0]
    w = v + transfer(u, 1.0)
    if (any(w /= [6.0, 7.0, 8.0, 9.0])) error stop 7

    ! 6. Differing element types (integer bit pattern -> real scalar)
    int_bits = [transfer(2.5, 0), transfer(9.5, 0)]
    w = v + transfer(int_bits, 1.0)
    if (any(w /= [3.5, 4.5, 5.5, 6.5])) error stop 8

    ! 7. Array expression as source of transfer inside an array expression
    w = v + transfer(v + 10.0, 1.0)
    if (any(w /= [12.0, 13.0, 14.0, 15.0])) error stop 9

    ! 8. Non-contiguous reversed array section as source of transfer
    w = v + transfer(v(4:1:-1), 1.0)
    if (any(w /= [5.0, 6.0, 7.0, 8.0])) error stop 10

    ! 9. Fused reductions containing transfer(v, 1.0)
    if (any(v + transfer(v, 1.0) /= [2.0, 3.0, 4.0, 5.0])) error stop 11
    s = sum(v + transfer(v, 1.0))
    if (s /= 14.0) error stop 12

    ! 10. `where` statement containing transfer(v, 1.0)
    w = 0.0
    where (v > 2.0)
        w = v + transfer(v, 1.0)
    end where
    if (any(w /= [0.0, 0.0, 4.0, 5.0])) error stop 13

    ! 10b. Aliasing `where` / `elsewhere` containing transfer(v, 1.0)
    v = [1.0, 2.0, 3.0, 4.0]
    where (v > 0.0)
        v = v + transfer(v, 1.0)
    end where
    if (any(v /= [2.0, 3.0, 4.0, 5.0])) error stop 14

    v = [1.0, 2.0, 3.0, 4.0]
    where (v > 2.0)
        v = v + transfer(v, 1.0)
    elsewhere
        v = v - transfer(v, 1.0)
    end where
    if (any(v /= [0.0, 1.0, 4.0, 5.0])) error stop 15

    v = [1.0, 2.0, 3.0, 4.0]
    where (v > transfer(v, 1.0))
        v = v + 10.0
    end where
    if (any(v /= [1.0, 12.0, 13.0, 14.0])) error stop 16

    ! 11. `allocate(..., source=...)` containing transfer(v, 1.0)
    v = [1.0, 2.0, 3.0, 4.0]
    allocate(alloc_w, source=v + transfer(v, 1.0))
    if (any(alloc_w /= [2.0, 3.0, 4.0, 5.0])) error stop 17
    deallocate(alloc_w)

    ! 12. Assumed-length and deferred-length character scalar molds
    int_bits = [transfer("abcd", 0), transfer("efgh", 0)]
    call check_assumed_char_mold(int_bits, "xxxx", char_out)
    if (char_out(1) /= "abcd" .or. char_out(2) /= "abcd") error stop 18

    mold_str = "xxxx"
    char_out = transfer(int_bits, mold_str)
    if (char_out(1) /= "abcd" .or. char_out(2) /= "abcd") error stop 19

    print *, "ok"
contains

    subroutine check_assumed_char_mold(a, mold, res)
        integer, intent(in) :: a(:)
        character(len=*), intent(in) :: mold
        character(len=*), intent(out) :: res(:)
        res = transfer(a, mold)
    end subroutine check_assumed_char_mold

end program transfer_54
