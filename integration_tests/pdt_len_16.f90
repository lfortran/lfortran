! Examples from the standard: the MEMBER(NAME_LEN) type with default
! initialization of non-len components and an explicitly initialized
! object overriding it (7.5.4.6 NOTE 3), the general_point(dim) type with
! generic procedures distinguished by its kind parameter and its
! keyword structure constructor (7.5.3.1 NOTE, 7.5.10 NOTE 5), and an
! object declared with CLASSOF-like same type parameters via a pointer
! (8.2 NOTE).
module pdt_len_16_m
    implicit none
    type :: single_score
        integer :: points = 0
    end type

    type :: member(name_len)
        integer, len :: name_len
        character(len=name_len) :: name
        integer :: team_no, handicap = 0
        type(single_score), pointer :: history => null()
    end type

    type :: general_point(dim)
        integer, kind :: dim
        real :: coordinates(dim)
    end type

    interface norm2_point
        module procedure norm2_2d, norm2_3d
    end interface
contains
    real function norm2_2d(p)
        type(general_point(2)), intent(in) :: p
        norm2_2d = p%coordinates(1)**2 + p%coordinates(2)**2
    end function

    real function norm2_3d(p)
        type(general_point(3)), intent(in) :: p
        norm2_3d = 100 + p%coordinates(1)**2 + p%coordinates(2)**2 + p%coordinates(3)**2
    end function
end module

program pdt_len_16
    use pdt_len_16_m
    implicit none
    type(member(9)) :: league(36)
    type(member(9)) :: organizer = member(9)("I. Manage", 1, 5, null())
    type(general_point(dim=3)) :: p3
    type(general_point(2)) :: p2

    if (league(1)%handicap /= 0) error stop "league(1)%handicap"
    if (league(36)%handicap /= 0) error stop "league(36)%handicap"
    if (associated(league(36)%history)) error stop "league(36)%history"
    if (league(17)%name_len /= 9) error stop "league name_len"
    if (len(league(17)%name) /= 9) error stop "league len(name)"
    league(2)%name = "A. Player"
    league(2)%team_no = 4
    if (league(2)%name /= "A. Player") error stop "league(2)%name"

    if (organizer%name /= "I. Manage") error stop "organizer%name"
    if (organizer%name_len /= 9) error stop "organizer%name_len"
    if (len(organizer%name) /= 9) error stop "len(organizer%name)"
    if (organizer%team_no /= 1 .or. organizer%handicap /= 5) error stop "organizer values"
    if (associated(organizer%history)) error stop "organizer%history"
    allocate(organizer%history)
    if (organizer%history%points /= 0) error stop "history default init"
    organizer%history%points = 12
    if (organizer%history%points /= 12) error stop "history points"
    deallocate(organizer%history)

    p3 = general_point(dim=3)([1.0, 2.0, 3.0])
    p2 = general_point(2)([3.0, 4.0])
    if (p3%dim /= 3 .or. size(p3%coordinates) /= 3) error stop "p3"
    if (p2%dim /= 2 .or. size(p2%coordinates) /= 2) error stop "p2"
    if (norm2_point(p2) /= 25.0) error stop "generic resolved to 2-D specific"
    if (norm2_point(p3) /= 114.0) error stop "generic resolved to 3-D specific"

    call same_params()
    print *, "ok"
contains
    subroutine same_params()
        type(member(5)), target :: mat
        type(member(5)), pointer :: mat_ref
        mat%name = "abcde"
        mat_ref => mat
        if (mat_ref%name_len /= 5) error stop "mat_ref%name_len"
        if (mat_ref%name /= "abcde") error stop "mat_ref%name"
        allocate(mat_ref)
        if (mat_ref%name_len /= 5 .or. len(mat_ref%name) /= 5) error stop "allocated mat_ref"
        if (mat_ref%handicap /= 0) error stop "allocated mat_ref default init"
        deallocate(mat_ref)
    end subroutine
end program
