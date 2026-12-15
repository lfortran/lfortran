! Type-bound procedures of a kind+len type: passed-object dummies
! class(t(k,*)) with the kind fixed, a generic binding whose specifics differ
! only in the kind parameter, pass(this) on a non-first argument, len-sized
! components passed to contiguous assumed-shape dummies, a large deferred-len
! object allocated on the heap, and a binding on a kind-only type whose
! passed-object dummy is class(t(k=1)) (7.5.5, C765, 15.4.3.4.5, C.11.6).
module pdt_len_64_m
    implicit none
    type :: field(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: v(n)
    contains
        procedure :: norm4
        procedure :: norm8
        generic :: norm => norm4, norm8
        procedure, pass(this) :: scale4
        procedure, pass(this) :: scale8
        generic :: scale => scale4, scale8
    end type
    type :: small(k)
        integer, kind :: k
        integer(k) :: v = 3
    contains
        procedure :: get => small_get
    end type
contains
    integer function small_get(self)
        class(small(k=1)), intent(in) :: self
        small_get = self%v
    end function
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    real(4) function sumc4(a)
        real(4), contiguous, intent(in) :: a(:)
        sumc4 = sum(a)
    end function
    real(8) function sumc8(a)
        real(8), contiguous, intent(in) :: a(:)
        sumc8 = sum(a)
    end function
    integer function norm4(self)
        class(field(4, *)), intent(in) :: self
        norm4 = 4
        if (sumc4(self%v) /= real(self%n, 4)) error stop "norm4 sum"
    end function
    integer function norm8(self)
        class(field(8, *)), intent(in) :: self
        norm8 = 8
        if (sumc8(self%v) /= real(self%n, 8)) error stop "norm8 sum"
    end function
    subroutine scale4(factor, this)
        real(4), intent(in) :: factor
        class(field(4, *)), intent(inout) :: this
        this%v = this%v * factor
    end subroutine
    subroutine scale8(factor, this)
        real(8), intent(in) :: factor
        class(field(8, *)), intent(inout) :: this
        this%v = this%v * factor
    end subroutine
    subroutine run(n)
        integer, intent(in) :: n
        type(field(4, n)) :: a
        type(field(8, n + 1)) :: b
        a%v = 1
        b%v = 1
        if (a%norm() /= 4) error stop "generic kind 4 runtime"
        if (b%norm() /= 8) error stop "generic kind 8 runtime"
        call a%scale(2.0_4)
        call b%scale(3.0_8)
        if (any(a%v /= 2.0_4) .or. size(a%v) /= n) error stop "scale4 runtime"
        if (any(b%v /= 3.0_8) .or. size(b%v) /= n + 1) error stop "scale8 runtime"
    end subroutine
end module

program pdt_len_64
    use pdt_len_64_m
    implicit none
    type(field(4, 3)) :: a
    type(field(8, 5)) :: b
    type(field(k=8, n=2)) :: c
    type(field(8, :)), allocatable :: big
    type(small(1)) :: sm

    a%v = 1
    b%v = 1
    c%v = 1
    if (a%norm() /= 4 .or. b%norm() /= 8 .or. c%norm() /= 8) error stop "generic norm"
    if (a%norm4() /= 4 .or. b%norm8() /= 8) error stop "specific norm"
    call a%scale(0.5_4)
    call c%scale(4.0_8)
    if (any(a%v /= 0.5_4) .or. any(c%v /= 4.0_8)) error stop "scale"
    allocate(field(k=8, n=rt(5000000)) :: big)
    big%v = 1
    if (big%norm() /= 8) error stop "large heap object"
    call big%scale(2.0_8)
    if (big%v(big%n) /= 2.0_8 .or. size(big%v) /= 5000000) error stop "large heap scale"
    deallocate(big)
    if (sm%get() /= 3 .or. kind(sm%v) /= 1) error stop "kind-only binding"
    call run(rt(2))
    call run(rt(6))
    print *, "ok"
end program
