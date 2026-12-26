! Deferred length with the older form of the length selector, character*(:)
module deferred_length_star_01_m
implicit none
type :: label_t
    character*(:), allocatable :: text
    character*(:), pointer :: alias => null()
end type
contains

    character*(:) function twice(s)
        allocatable :: twice
        character*(*), intent(in) :: s
        twice = s//s
    end function

    subroutine extend(s, tail)
        character*(:), allocatable, intent(inout) :: s
        character*(*), intent(in) :: tail
        s = s//tail
    end subroutine

end module

program deferred_length_star_01
    use deferred_length_star_01_m
    implicit none
    character*(:), allocatable :: a, words(:)
    character*7, target :: seven = 'seventh'
    type(label_t) :: l

    if (allocated(a)) error stop 1
    a = 'ab'
    if (len(a) /= 2 .or. a /= 'ab') error stop 2
    call extend(a, 'cde')
    if (len(a) /= 5 .or. a /= 'abcde') error stop 3
    a = twice(a)
    if (len(a) /= 10 .or. a /= 'abcdeabcde') error stop 4

    allocate(character(3) :: words(2))
    words = ['one', 'two']
    if (len(words) /= 3 .or. words(2) /= 'two') error stop 5

    l%text = 'label'
    l%alias => seven(3:)
    if (len(l%text) /= 5 .or. l%text /= 'label') error stop 6
    if (len(l%alias) /= 5 .or. l%alias /= 'venth') error stop 7
end program
