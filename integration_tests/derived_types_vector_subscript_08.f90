program derived_types_vector_subscript_08
  implicit none

  type :: bnd_el_t
    integer :: vertex(2) = [1, 2]
  end type bnd_el_t

  type :: bnd_scalar_t
    integer :: vertex = 1
  end type bnd_scalar_t

  type :: inner_t
    integer :: val = 0
  end type inner_t

  type :: node_t
    integer :: boundary = 3
    real(8) :: x(2, 2, 2) = 0.0d0
    type(inner_t) :: inner
    character(len=5) :: name = "abcde"
  end type node_t

  type :: bnd_el_list_t
    integer :: n_bnd_elements = 0
    type(bnd_el_t), allocatable :: bnd_element(:)
  end type bnd_el_list_t

  type :: node_list_t
    type(node_t), allocatable :: node(:)
  end type node_list_t

  type(bnd_el_t), allocatable :: bnd_elements(:)
  type(bnd_scalar_t), allocatable :: bnd_scalars(:)
  type(node_t) :: nodes(4), nodes2d(3, 2)
  type(bnd_el_list_t) :: bnd_elm_list
  type(node_list_t) :: node_list
  class(node_t), allocatable :: cnodes(:)
  integer, allocatable :: res(:)
  integer :: n, s, i_bnd_start, d, elem_res(2)

  nodes(1)%boundary = 3; nodes(1)%x(1, 1, 1) = 4.0d0
  nodes(1)%inner%val = 10; nodes(1)%name = "hello"
  nodes(2)%boundary = 1; nodes(2)%x(1, 1, 1) = 2.0d0
  nodes(2)%inner%val = 20; nodes(2)%name = "world"
  nodes(3)%boundary = 3; nodes(3)%x(1, 1, 1) = 1.5d0
  nodes(3)%inner%val = 30; nodes(3)%name = "helps"
  nodes(4)%boundary = 2; nodes(4)%x(1, 1, 1) = 0.5d0
  nodes(4)%inner%val = 40; nodes(4)%name = "other"

  allocate(bnd_elements(0:2))
  bnd_elements(0)%vertex = [1, 2]
  bnd_elements(1)%vertex = [2, 3]
  bnd_elements(2)%vertex = [3, 2]

  ! Reductions with array component element vector subscript
  n = count(nodes(bnd_elements%vertex(1))%boundary == 3)
  if (n /= 2) error stop 1

  s = sum(nodes(bnd_elements%vertex(1))%boundary)
  if (s /= 7) error stop 2

  if (.not. any(nodes(bnd_elements%vertex(2))%boundary == 3)) error stop 3
  if (.not. all(nodes(bnd_elements%vertex(1))%boundary > 0)) error stop 4

  ! Direct assignment
  allocate(res(3))
  res = nodes(bnd_elements%vertex(1))%boundary
  if (any(res /= [3, 1, 3])) error stop 5

  ! Scalar component vector subscript
  allocate(bnd_scalars(3))
  bnd_scalars(1)%vertex = 1
  bnd_scalars(2)%vertex = 4
  bnd_scalars(3)%vertex = 3

  n = count(nodes(bnd_scalars%vertex)%boundary == 3)
  if (n /= 2) error stop 6

  s = sum(nodes(bnd_scalars%vertex)%boundary)
  if (s /= 8) error stop 7

  res = nodes(bnd_scalars%vertex)%boundary
  if (any(res /= [3, 2, 3])) error stop 8

  ! Inquiry intrinsics on vector-subscripted derived-type arrays & components
  if (size(nodes(bnd_elements%vertex(1))) /= 3) error stop 9
  if (size(nodes(bnd_elements%vertex(1))%boundary) /= 3) error stop 10
  if (size(nodes(bnd_scalars%vertex)) /= 3) error stop 11
  if (size(nodes(bnd_scalars%vertex)%boundary) /= 3) error stop 12
  if (lbound(nodes(bnd_elements%vertex(1)), 1) /= 1) error stop 13
  if (ubound(nodes(bnd_elements%vertex(1)), 1) /= 3) error stop 14
  if (lbound(nodes(bnd_scalars%vertex)%boundary, 1) /= 1) error stop 15
  if (ubound(nodes(bnd_scalars%vertex)%boundary, 1) /= 3) error stop 16

  ! Runtime dim inquiries (directly exercise replace_ArraySize / replace_ArrayBound)
  d = 1
  if (size(nodes(bnd_elements%vertex(1)), d) /= 3) error stop 26
  if (size(nodes(bnd_elements%vertex(1))%boundary, d) /= 3) error stop 27
  if (ubound(nodes(bnd_elements%vertex(1))%boundary, d) /= 3) error stop 28
  if (lbound(nodes(bnd_scalars%vertex)%boundary, d) /= 1) error stop 29

  ! Nested derived-type array section + component element vector subscript + minloc
  allocate(node_list%node(4))
  node_list%node = nodes
  bnd_elm_list%n_bnd_elements = 3
  allocate(bnd_elm_list%bnd_element(4))
  bnd_elm_list%bnd_element(1:3) = bnd_elements
  bnd_elm_list%bnd_element(4)%vertex = [4, 4]

  i_bnd_start = minloc( &
      node_list%node(bnd_elm_list%bnd_element(1:bnd_elm_list%n_bnd_elements)%vertex(1))%x(1, 1, 1), &
      dim=1, &
      mask=(node_list%node(bnd_elm_list%bnd_element(1:bnd_elm_list%n_bnd_elements)%vertex(1))%boundary == 3 &
            .and. node_list%node(bnd_elm_list%bnd_element(1:bnd_elm_list%n_bnd_elements)%vertex(2))%boundary == 1))
  if (i_bnd_start /= 3) error stop 17

  ! LHS assignment through component vector subscript
  nodes(bnd_elements%vertex(1))%boundary = [11, 22, 33]
  if (nodes(1)%boundary /= 11 .or. nodes(2)%boundary /= 22 .or. nodes(3)%boundary /= 33) error stop 18

  nodes(bnd_scalars%vertex)%boundary = 9
  if (nodes(1)%boundary /= 9 .or. nodes(4)%boundary /= 9 .or. nodes(3)%boundary /= 9) error stop 19
  if (nodes(2)%boundary /= 22) error stop 20

  nodes(bnd_elements(0:1)%vertex(1))%x(1, 1, 1) = 42.0d0
  if (abs(nodes(1)%x(1, 1, 1) - 42.0d0) > 1.0d-12 .or. &
      abs(nodes(2)%x(1, 1, 1) - 42.0d0) > 1.0d-12 .or. &
      abs(nodes(3)%x(1, 1, 1) - 1.5d0) > 1.0d-12) error stop 21

  ! Nested struct component & character component substring
  if (sum(nodes(bnd_elements%vertex(1))%inner%val) /= 60) error stop 22
  if (count(nodes(bnd_elements%vertex(1))%name(1:3) == "hel") /= 2) error stop 23

  ! Polymorphic class array read and LHS write through component vector subscript
  allocate(node_t :: cnodes(4))
  cnodes(1)%boundary = 3
  cnodes(2)%boundary = 1
  cnodes(3)%boundary = 3
  cnodes(4)%boundary = 2
  if (count(cnodes(bnd_elements%vertex(1))%boundary == 3) /= 2) error stop 24
  cnodes(bnd_elements%vertex(1))%boundary = [7, 8, 9]
  if (cnodes(1)%boundary /= 7 .or. cnodes(2)%boundary /= 8 .or. &
      cnodes(3)%boundary /= 9 .or. cnodes(4)%boundary /= 2) error stop 25

  ! Self-aliasing LHS/RHS assignment through component vector subscripts
  nodes(1)%boundary = 10
  nodes(2)%boundary = 20
  nodes(3)%boundary = 30
  nodes(bnd_elements%vertex(1))%boundary = nodes(bnd_elements%vertex(2))%boundary
  if (nodes(1)%boundary /= 20 .or. nodes(2)%boundary /= 30 .or. &
      nodes(3)%boundary /= 20) error stop 30

  ! 2D derived-type array with component vector subscript + scalar index & elemental sum(..., dim=1)
  nodes2d(1, 1)%boundary = 1; nodes2d(1, 2)%boundary = 2
  nodes2d(2, 1)%boundary = 3; nodes2d(2, 2)%boundary = 4
  nodes2d(3, 1)%boundary = 5; nodes2d(3, 2)%boundary = 6
  if (count(nodes2d(bnd_elements%vertex(1), 2)%boundary >= 4) /= 2) error stop 31
  nodes2d(bnd_elements(0:1)%vertex(1), 2)%boundary = [70, 80]
  if (nodes2d(1, 2)%boundary /= 70 .or. nodes2d(2, 2)%boundary /= 80 .or. &
      nodes2d(3, 2)%boundary /= 6) error stop 32

  elem_res = add_one(sum(nodes2d(1:2, 1:2)%boundary, dim=1))
  if (elem_res(1) /= 5 .or. elem_res(2) /= 151) error stop 33

  print *, "ok"
contains
  elemental integer function add_one(x)
    integer, intent(in) :: x
    add_one = x + 1
  end function add_one
end program derived_types_vector_subscript_08
