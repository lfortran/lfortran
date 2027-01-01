! An intent(out) array dummy of class(t) is reset by its dynamic type: the
! allocatable components that an extension adds are deallocated and its default
! initialization is applied, after the finalizable components were finalized.
module class_intent_out_array_reset_01_mod
    implicit none
    character(len=40) :: log = ''

    type :: handle
        integer :: id = 0
    contains
        final :: close_handle, close_handles
    end type

    type :: box
        integer :: id = 3
    end type
    type, extends(box) :: crate
        integer, allocatable :: items(:)
        integer :: weight = 9
        integer :: sizes(2) = [4, 5]
        integer :: untouched
    end type
    type, extends(crate) :: labeled_crate
        character(len=:), allocatable :: label
        real, pointer :: scale => null()
        type(box) :: inner = box(6)
    end type
    type, extends(box) :: guarded
        type(handle) :: first
        type(handle) :: more(2)
    end type

    ! Its final subroutine is for a scalar, so it does not apply to an array.
    type, extends(box) :: scalar_final
        integer :: count = 7
    contains
        final :: close_scalar
    end type

    ! No component of the declared type has anything to reset.
    type, abstract :: shape
    end type
    type, extends(shape) :: circle
        real :: radius = 1.5
        real, allocatable :: points(:)
    end type
contains
    subroutine close_handle(self)
        type(handle), intent(inout) :: self
        if (self%id == 0) return
        write (log(len_trim(log) + 1:), '(i0)') self%id
    end subroutine

    subroutine close_handles(self)
        type(handle), intent(inout) :: self(:)
        integer :: i
        do i = 1, size(self)
            call close_handle(self(i))
        end do
    end subroutine

    subroutine close_scalar(self)
        type(scalar_final), intent(inout) :: self
        write (log(len_trim(log) + 1:), '(a, i0)') 's', self%count
    end subroutine

    subroutine reset(b)
        class(box), intent(out) :: b(:)
        if (any(b%id /= 3)) error stop 1
    end subroutine

    subroutine reset_explicit(b, n)
        integer, intent(in) :: n
        class(box), intent(out) :: b(n)
        if (any(b%id /= 3)) error stop 2
    end subroutine

    subroutine reset_lower(b, n)
        integer, intent(in) :: n
        class(box), intent(out) :: b(-1:n - 2)
        if (any(b%id /= 3)) error stop 3
    end subroutine

    subroutine reset_matrix(b)
        class(box), intent(out) :: b(0:, :)
        if (any(b%id /= 3)) error stop 4
    end subroutine

    subroutine reset_optional(b, c)
        class(box), intent(out), optional :: b(:)
        class(box), intent(out), optional :: c(:, :)
        if (present(b)) then
            if (any(b%id /= 3)) error stop 5
        end if
        if (present(c)) then
            if (any(c%id /= 3)) error stop 6
        end if
    end subroutine

    subroutine reset_crates(b)
        class(crate), intent(out) :: b(:)
        integer :: i
        do i = 1, size(b)
            if (b(i)%weight /= 9 .or. allocated(b(i)%items)) error stop 7
        end do
    end subroutine

    subroutine reset_shapes(s)
        class(shape), intent(out) :: s(:)
        if (size(s) /= 2) error stop 8
    end subroutine

    elemental subroutine fill(b)
        class(crate), intent(inout) :: b
        b%id = 100
        b%weight = 101
        b%sizes = 102
        b%untouched = 103
        if (.not. allocated(b%items)) allocate(b%items(3))
        b%items = 104
        select type (b)
        type is (labeled_crate)
            b%label = 'label'
            b%inner%id = 105
        end select
    end subroutine

    elemental logical function is_reset(b)
        class(crate), intent(in) :: b
        is_reset = b%id == 3 .and. b%weight == 9 .and. b%sizes(1) == 4 &
            .and. b%sizes(2) == 5 .and. .not. allocated(b%items)
        select type (b)
        type is (labeled_crate)
            is_reset = is_reset .and. .not. allocated(b%label) &
                .and. .not. associated(b%scale) .and. b%inner%id == 6
        end select
    end function

    elemental logical function is_filled(b)
        class(crate), intent(in) :: b
        is_filled = b%id == 100 .and. b%weight == 101 .and. b%sizes(1) == 102 &
            .and. b%sizes(2) == 102 .and. b%untouched == 103
        if (is_filled) is_filled = allocated(b%items)
        if (is_filled) is_filled = size(b%items) == 3 .and. all(b%items == 104)
    end function
end module

program class_intent_out_array_reset_01
    use class_intent_out_array_reset_01_mod
    implicit none
    call arrays()
    call sections()
    call matrices()
    call polymorphic()
    call finals()
    call shapes()
    print '(a)', 'class_intent_out_array_reset_01 ok'
contains
    subroutine arrays()
        type(crate) :: a(3), none(0)
        type(labeled_crate) :: b(2)
        real, target :: x
        integer :: i
        call fill(a)
        if (.not. all(is_filled(a))) error stop 10
        call reset(a)
        if (.not. all(is_reset(a))) error stop 11
        call fill(a)
        call reset_explicit(a, 3)
        if (.not. all(is_reset(a))) error stop 12
        call fill(a)
        call reset_lower(a, 2)
        if (.not. all(is_reset(a(1:2)))) error stop 13
        if (.not. is_filled(a(3))) error stop 14
        call reset_crates(a)
        if (.not. all(is_reset(a))) error stop 15

        call fill(b)
        do i = 1, 2
            b(i)%scale => x
        end do
        call reset(b)
        if (.not. all(is_reset(b))) error stop 16
        call fill(b)
        call reset_crates(b)
        if (.not. all(is_reset(b))) error stop 17
        call fill(b)
        call reset_explicit(b, 2)
        if (.not. all(is_reset(b))) error stop 18

        call reset(none)
        call reset_explicit(none, 0)
        call fill(a)
        call reset(a(3:2))
        call reset_explicit(a, 0)
        if (.not. all(is_filled(a))) error stop 19

        call reset_optional()
        call reset_optional(a)
        if (.not. all(is_reset(a))) error stop 20
    end subroutine

    subroutine sections()
        type(crate) :: a(6)
        call fill(a)
        call reset(a(2:6:2))
        if (.not. all(is_reset(a(2:6:2)))) error stop 30
        if (.not. all(is_filled(a(1:5:2)))) error stop 31
        call fill(a)
        call reset(a(5:1:-4))
        if (.not. all(is_reset(a([1, 5])))) error stop 32
        if (.not. all(is_filled(a([2, 3, 4, 6])))) error stop 33
        call fill(a)
        call reset_explicit(a(3:4), 2)
        if (.not. all(is_reset(a(3:4)))) error stop 34
        if (.not. all(is_filled(a([1, 2, 5, 6])))) error stop 35
    end subroutine

    subroutine matrices()
        type(crate) :: a(4, 3)
        call fill(a)
        call reset_matrix(a)
        if (.not. all(is_reset(a))) error stop 40
        call fill(a)
        call reset_matrix(a(1:3:2, 2:3))
        if (.not. all(is_reset(a(1:3:2, 2:3)))) error stop 41
        if (.not. all(is_filled(a(:, 1)))) error stop 42
        if (.not. all(is_filled(a(2:4:2, :)))) error stop 43
        call fill(a)
        call reset(a(3, :))
        if (.not. all(is_reset(a(3, :)))) error stop 44
        if (.not. all(is_filled(a([1, 2, 4], :)))) error stop 45
        call fill(a)
        call reset_optional(c=a)
        if (.not. all(is_reset(a))) error stop 46
    end subroutine

    subroutine polymorphic()
        class(box), allocatable :: a(:)
        allocate(labeled_crate :: a(4))
        select type (a)
        class is (crate)
            call fill(a)
        end select
        call reset(a(1:3:2))
        select type (a)
        class is (crate)
            if (.not. all(is_reset(a(1:3:2)))) error stop 50
            if (.not. all(is_filled(a(2:4:2)))) error stop 51
        end select
        call reset(a)
        select type (a)
        class is (crate)
            if (.not. all(is_reset(a))) error stop 52
        end select
    end subroutine

    subroutine finals()
        type(guarded) :: a(2)
        type(scalar_final) :: b(2)
        integer :: i
        do i = 1, 2
            a(i)%first%id = 3 * i - 2
            a(i)%more%id = [3 * i - 1, 3 * i]
        end do
        log = ''
        call reset(a)
        if (len_trim(log) /= 6) error stop 60
        do i = 1, 6
            if (index(log, achar(iachar('0') + i)) == 0) error stop 61
        end do
        if (any(a%first%id /= 0)) error stop 62
        if (any(a(1)%more%id /= 0) .or. any(a(2)%more%id /= 0)) error stop 63

        b%count = 8
        log = ''
        call reset(b)
        if (log /= '') error stop 64
        if (any(b%count /= 7)) error stop 65
    end subroutine

    subroutine shapes()
        type(circle) :: c(2)
        c%radius = 4.0
        allocate(c(1)%points(5))
        call reset_shapes(c)
        if (any(c%radius /= 1.5) .or. allocated(c(1)%points)) error stop 70
    end subroutine
end program
