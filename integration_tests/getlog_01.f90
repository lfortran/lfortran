! GETLOG is a GNU extension: the login name, blank padded or truncated.
! The name itself depends on the system and can be blank, so only the
! consistency of the results is checked.
program getlog_01
    implicit none
    type :: user_t
        integer :: before = 1
        character(300) :: name
        integer :: after = 2
    end type
    character(300) :: name, again
    character(1) :: short
    character(0) :: empty
    character(:), allocatable :: exact
    type(user_t) :: users(2)

    ! Every character is defined, without a trailing NUL
    name = repeat(achar(1), len(name))
    call getlog(name)
    if (index(name, achar(1)) /= 0) error stop 1
    if (index(name, achar(0)) /= 0) error stop 2
    if (len_trim(name) == len(name)) error stop 3

    call getlog(again)
    if (again /= name) error stop 4

    short = achar(1)
    call getlog(short)
    if (short /= name(1:1)) error stop 5

    call getlog(empty)

    allocate (character(len_trim(name)) :: exact)
    call getlog(exact)
    if (len(exact) /= len_trim(name)) error stop 6
    if (exact /= name) error stop 7

    again = repeat('!', len(again))
    call getlog(again(2:3))
    if (again(1:1) /= '!' .or. again(4:4) /= '!') error stop 8
    if (again(2:3) /= name(1:2)) error stop 9

    call getlog(users(2)%name)
    if (users(2)%name /= name) error stop 10
    if (users(2)%before /= 1 .or. users(2)%after /= 2) error stop 11
end program
