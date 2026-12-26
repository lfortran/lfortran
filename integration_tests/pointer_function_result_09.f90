! `p = f()`, where the function returns a pointer to an object of derived
! type: the value is copied to the target of `p`, and `p` keeps its target.
! The associate name of SELECT TYPE is associated with what `f()` points to.
module pointer_function_result_09_m
    implicit none

    type :: record
        integer :: key = 0
        character(:), allocatable :: label
        type(record), pointer :: next => null()
    end type

    type :: holder
        type(record), pointer :: item => null()
        type(record), pointer :: many(:) => null()
        integer, pointer :: number => null()
    contains
        procedure :: get
    end type

    type(record), pointer :: head => null()
    integer, target :: counter = 4
    type(record), target :: three_entries(3)
contains
    recursive function find(from, key) result(found)
        type(record), pointer :: from, found
        integer, intent(in) :: key
        found => from
        if (.not. associated(from)) return
        if (from%key /= key) found => find(from%next, key)
    end function

    function get(self) result(item)
        class(holder), intent(in) :: self
        type(record), pointer :: item
        item => self%item
    end function

    function first() result(item)
        type(record), pointer :: item
        item => head
    end function

    function polymorphic_entries() result(entries)
        class(record), pointer :: entries(:)
        entries => three_entries
    end function

    function count_pointer() result(c)
        integer, pointer :: c
        c => counter
    end function

    subroutine prepend(key, label)
        integer, intent(in) :: key
        character(*), intent(in) :: label
        type(record), pointer :: new
        allocate(new)
        new%key = key
        new%label = label
        new%next => head
        head => new
    end subroutine

    ! The result variable is assigned to
    function copy_of(key) result(new)
        integer, intent(in) :: key
        type(record), pointer :: new
        allocate(new)
        new = find(head, key)
        nullify(new%next)
    end function

    subroutine free(list)
        type(record), pointer :: list, next
        do while (associated(list))
            next => list%next
            deallocate(list)
            list => next
        end do
    end subroutine
end module

program pointer_function_result_09
    use pointer_function_result_09_m
    implicit none
    type(record), pointer :: p, kept, chain, last
    type(holder) :: h
    type(holder), pointer :: hp
    integer :: i

    call prepend(3, "three")
    call prepend(2, "two")
    call prepend(1, "one")

    allocate(p)
    kept => p
    p = find(head, 2)
    if (.not. associated(p, kept)) error stop 1
    if (associated(p, head%next)) error stop 2
    if (p%key /= 2 .or. p%label /= "two") error stop 3
    p%key = 20
    p%label = "changed"
    if (head%next%key /= 2 .or. head%next%label /= "two") error stop 4
    p = first()
    if (.not. associated(p, kept)) error stop 5
    if (p%key /= 1 .or. .not. associated(p%next, head%next)) error stop 6

    ! Components
    allocate(h%item)
    kept => h%item
    h%item = find(head, 3)
    if (.not. associated(h%item, kept)) error stop 7
    if (h%item%label /= "three") error stop 8
    h%item%key = 30
    if (associated(find(head, 30))) error stop 9
    p = h%get()
    if (associated(p, h%item) .or. p%key /= 30) error stop 10
    allocate(hp)
    allocate(hp%item)
    hp%item = h%get()
    if (associated(hp%item, h%item) .or. hp%item%key /= 30) error stop 11
    hp%item = hp%get()
    if (hp%item%key /= 30 .or. hp%item%label /= "three") error stop 12
    allocate(h%number)
    h%number = count_pointer()
    if (associated(h%number, counter) .or. h%number /= 4) error stop 13
    allocate(h%many(2))
    h%many(2) = find(head, 2)
    if (h%many(1)%key /= 0 .or. h%many(2)%key /= 2) error stop 14

    ! Copies of the entries are chained, and the list stays as it is
    allocate(chain)
    chain = find(head, 1)
    last => chain
    do i = 2, 3
        allocate(last%next)
        last%next = find(head, i)
        last => last%next
    end do
    nullify(last%next)
    chain%next%key = 200
    do i = 1, 3
        if (.not. associated(find(head, i))) error stop 15
    end do

    kept => copy_of(1)
    if (associated(kept%next) .or. .not. associated(head%next)) error stop 16

    ! A pointer assignment still changes the target
    p%key = 0
    last => p
    p => find(head, 1)
    if (.not. associated(p, head)) error stop 17

    select type (entries => polymorphic_entries())
    type is (record)
        if (size(entries) /= 3) error stop 18
        entries(2)%key = 7
    class default
        error stop 19
    end select
    if (three_entries(2)%key /= 7) error stop 20

    deallocate(last, kept, h%item, h%number, h%many, hp%item)
    deallocate(hp)
    call free(chain)
    call free(head)
    print *, "ok"
end program
