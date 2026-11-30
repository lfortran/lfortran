! Transformational and elemental intrinsics on arrays of a len-parameterized
! type; each result has the type parameters of its source: RESHAPE (with
! PAD), PACK (with VECTOR), UNPACK, SPREAD, CSHIFT, EOSHIFT (BOUNDARY with the
! same len), MERGE, TRANSPOSE, TRANSFER round trip (of a type whose
! components do not depend on its len parameter: the physical representation
! of one that does is processor dependent), the array inquiries and
! STORAGE_SIZE (16.9.175, 16.9.158, 16.9.77, 16.9.139, 16.9.212).
module pdt_len_77_m
    implicit none
    type :: t(n)
        integer, len :: n
        integer :: a(n)
    end type
    type :: flat(n)
        integer, len :: n
        integer :: a(2)
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    integer function tag(x)
        type(t(*)), intent(in) :: x
        tag = x%a(1)
    end function
    subroutine run(n)
        integer, intent(in) :: n
        type(t(n)) :: v(6), b, m2(2, 3), m3(3, 2), sp(4, 2), pk(3)
        type(t(:)), allocatable :: r(:), q(:, :)
        logical :: mask(6)
        integer :: i
        do i = 1, 6
            v(i)%a = i
        end do
        b%a = -1
        mask = [.true., .false., .true., .false., .true., .false.]
        m2 = reshape(v, [2, 3])
        if (m2(2, 3)%n /= n .or. tag(m2(2, 3)) /= 6 .or. tag(m2(1, 2)) /= 3) error stop "reshape"
        q = reshape(v(1:4), [3, 2], pad=[b])
        if (q(3, 2)%n /= n .or. any(shape(q) /= [3, 2]) .or. tag(q(2, 2)) /= -1) error stop "reshape pad"
        r = pack(v, mask)
        if (size(r) /= 3 .or. r(1)%n /= n .or. tag(r(3)) /= 5) error stop "pack"
        pk = pack(v(1:3), [.false., .true., .false.], vector=[b, b, b])
        if (tag(pk(1)) /= 2 .or. tag(pk(2)) /= -1) error stop "pack vector"
        r = unpack(pk, mask, v)
        if (size(r) /= 6 .or. tag(r(1)) /= 2 .or. tag(r(2)) /= 2 .or. tag(r(3)) /= -1) error stop "unpack"
        sp = spread(v(1:2), 1, 4)
        if (tag(sp(4, 2)) /= 2 .or. sp(4, 2)%n /= n) error stop "spread"
        r = cshift(v, 2)
        if (tag(r(1)) /= 3 .or. tag(r(6)) /= 2) error stop "cshift"
        r = eoshift(v, -2, boundary=b)
        if (tag(r(1)) /= -1 .or. tag(r(3)) /= 1 .or. r(6)%n /= n) error stop "eoshift"
        r = merge(v, spread(b, 1, 6), mask)
        if (tag(r(1)) /= 1 .or. tag(r(2)) /= -1) error stop "merge array"
        b = merge(v(4), v(5), .false.)
        if (tag(b) /= 5) error stop "merge scalar"
        m3 = transpose(m2)
        if (tag(m3(3, 1)) /= 5 .or. m3(3, 2)%n /= n) error stop "transpose"
        if (size(m3) /= 6 .or. rank(m3) /= 2 .or. any(ubound(m3) /= [3, 2])) error stop "inquiry"
        if (storage_size(b) <= 0) error stop "storage_size"
    end subroutine
end module

program pdt_len_77
    use pdt_len_77_m
    implicit none
    type(t(2)) :: w(-1:4)
    type(flat(2)) :: x, xs(1), ys(1)
    integer, allocatable :: bits(:)

    x%a = [123, -456]
    xs(1) = x
    bits = transfer(xs, [0])
    ys = transfer(bits, xs, size(xs))
    if (any(ys(1)%a /= x%a)) error stop "transfer round trip"
    if (size(w) /= 6 .or. lbound(w, 1) /= -1 .or. ubound(w, 1) /= 4) error stop "bounds"
    if (any(shape(w) /= [6]) .or. rank(w) /= 1 .or. w(4)%n /= 2) error stop "shape"
    call run(rt(1))
    call run(rt(3))
    print *, "ok"
end program
