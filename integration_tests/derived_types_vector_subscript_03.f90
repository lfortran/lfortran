program derived_types_vector_subscript_03
    implicit none
    type :: mesh_t
        logical :: visible = .false.
        integer :: tag = 0
    end type
    type :: doc_t
        type(mesh_t), allocatable :: meshes(:)
    end type
    type :: state_t
        type(doc_t) :: document
    end type
    type(state_t) :: s
    integer :: ids(2)

    allocate(s%document%meshes(3))
    s%document%meshes(1) = mesh_t(.true., 10)
    s%document%meshes(2) = mesh_t(.false., 20)
    s%document%meshes(3) = mesh_t(.true., 30)

    ids = [1, 3]
    if (.not. all(s%document%meshes(ids)%visible)) error stop 1
    if (sum(s%document%meshes(ids)%tag) /= 40) error stop 2

    ids = [1, 2]
    if (all(s%document%meshes(ids)%visible)) error stop 3
    if (.not. any(s%document%meshes(ids)%visible)) error stop 4
    print *, "ok"
end program
