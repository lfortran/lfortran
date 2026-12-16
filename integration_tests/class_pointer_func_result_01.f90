module class_pointer_func_result_01_mod
   implicit none

   type :: Map
      integer :: n = 42
   contains
      procedure :: get_n => map_get_n
   end type

   type, extends(Map) :: SubMap
      integer :: extra = 100
   contains
      procedure :: get_n => submap_get_n
   end type

   type :: Holder
      type(Map) :: mp
      type(SubMap) :: smp
   contains
      procedure :: get_map
      procedure :: get_submap
   end type

contains

   integer function map_get_n(this)
      class(Map), intent(in) :: this
      map_get_n = this%n
   end function

   integer function submap_get_n(this)
      class(SubMap), intent(in) :: this
      submap_get_n = this%n + this%extra
   end function

   function get_map(this) result(ptr)
      type(Map), pointer :: ptr
      class(Holder), target, intent(in) :: this
      ptr => this%mp
   end function

   function get_submap(this) result(ptr)
      type(SubMap), pointer :: ptr
      class(Holder), target, intent(in) :: this
      ptr => this%smp
   end function

   function free_get_map(x) result(ptr)
      type(Map), pointer :: ptr
      type(Map), target, intent(in) :: x
      ptr => x
   end function

end module

program class_pointer_func_result_01
   use class_pointer_func_result_01_mod
   implicit none
   type(Holder), target :: h
   type(Map), target :: local_map
   class(Map), pointer :: p
   class(*), pointer :: u

   ! Type-bound function returning type(Map), pointer -> class(Map), pointer
   p => h%get_map()
   if (p%get_n() /= 42) error stop 1

   ! Type-bound function returning type(SubMap), pointer -> class(Map), pointer
   p => h%get_submap()
   if (p%get_n() /= 142) error stop 2

   ! Re-associate back to base type via free module function
   local_map%n = 7
   p => free_get_map(local_map)
   if (p%get_n() /= 7) error stop 3

   ! Unlimited polymorphic pointer target
   u => h%get_map()
   select type (u)
   type is (Map)
      if (u%get_n() /= 42) error stop 4
   class default
      error stop 5
   end select
end program
