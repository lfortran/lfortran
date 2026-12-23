! Default initialization of procedure pointer components in derived types
! (lfortran/lfortran#21267): structure constructors omitting default-initialized
! procedure pointer components (private/public, nopass/pass, => target and
! => null()), bare declarations, arrays, allocatables, and constructor overrides.
module procedure_pointer_58_mod
   implicit none
   private
   public :: MyType, PassType, NullType, PublicType, OuterType, get_seven, get_ten_pass

   abstract interface
      function get_number() result(res)
         real :: res
      end function get_number
   end interface

   type :: MyType
      private
      procedure(get_number), pointer, nopass :: fptr => get_four
   contains
      procedure :: get
   end type MyType

   type :: PassType
      real :: scale = 2.0
      procedure(get_number_pass), pointer, pass :: fptr => get_five_pass
   end type PassType

   abstract interface
      function get_number_pass(self) result(res)
         import :: PassType
         class(PassType), intent(in) :: self
         real :: res
      end function get_number_pass
   end interface

   type :: NullType
      procedure(get_number), pointer, nopass :: fptr => null()
   end type NullType

   type :: PublicType
      procedure(get_number), pointer, nopass :: fptr => get_four
   end type PublicType

   type :: OuterType
      type(MyType) :: inner
   end type OuterType

contains
   function get(self) result(res)
      class(MyType), intent(in) :: self
      real                      :: res
      res = self%fptr()
   end function get

   function get_four() result(res)
      real :: res
      res = 4.0
   end function get_four

   function get_seven() result(res)
      real :: res
      res = 7.0
   end function get_seven

   function get_five_pass(self) result(res)
      class(PassType), intent(in) :: self
      real :: res
      res = 5.0 * self%scale
   end function get_five_pass

   function get_ten_pass(self) result(res)
      class(PassType), intent(in) :: self
      real :: res
      res = 10.0 * self%scale
   end function get_ten_pass
end module procedure_pointer_58_mod

module procedure_pointer_58_user
   use procedure_pointer_58_mod, only: MyType, PassType, NullType, PublicType, OuterType, &
      get_seven, get_ten_pass
   implicit none
contains
   subroutine check_from_other_module()
      type(MyType) :: obj, bare_obj, arr(2)
      type(MyType), allocatable :: aobj
      type(PassType) :: pobj, pbare
      type(NullType) :: nobj, nbare
      type(PublicType) :: pub1, pub2, pub3
      type(OuterType) :: outer1, outer2

      ! Structure constructor with private default-initialized proc pointer
      ! whose target (get_four) is private to procedure_pointer_58_mod
      obj = MyType()
      if (abs(obj%get() - 4.0) > 1e-6) error stop 1

      ! Bare declaration, array, and allocatable default initialization
      if (abs(bare_obj%get() - 4.0) > 1e-6) error stop 2
      if (abs(arr(1)%get() - 4.0) > 1e-6) error stop 3
      if (abs(arr(2)%get() - 4.0) > 1e-6) error stop 4
      allocate(MyType :: aobj)
      if (abs(aobj%get() - 4.0) > 1e-6) error stop 5

      ! Pass procedure pointer component: default ctor, bare decl, and override
      pobj = PassType()
      if (abs(pobj%fptr() - 10.0) > 1e-6) error stop 6
      if (abs(pbare%fptr() - 10.0) > 1e-6) error stop 7
      pobj = PassType(scale=3.0)
      if (abs(pobj%fptr() - 15.0) > 1e-6) error stop 8
      pobj = PassType(scale=3.0, fptr=get_ten_pass)
      if (abs(pobj%fptr() - 30.0) > 1e-6) error stop 9

      ! => null() default initialization
      nobj = NullType()
      if (associated(nobj%fptr)) error stop 10
      if (associated(nbare%fptr)) error stop 11
      nobj = NullType(get_seven)
      if (.not. associated(nobj%fptr)) error stop 12
      if (abs(nobj%fptr() - 7.0) > 1e-6) error stop 13

      ! Overriding non-null default in constructor (with target and with null())
      pub1 = PublicType()
      if (abs(pub1%fptr() - 4.0) > 1e-6) error stop 14
      pub2 = PublicType(get_seven)
      if (abs(pub2%fptr() - 7.0) > 1e-6) error stop 15
      pub3 = PublicType(null())
      if (associated(pub3%fptr)) error stop 16

      ! Nested derived type
      outer1 = OuterType(MyType())
      if (abs(outer1%inner%get() - 4.0) > 1e-6) error stop 17
      if (abs(outer2%inner%get() - 4.0) > 1e-6) error stop 18
   end subroutine check_from_other_module
end module procedure_pointer_58_user

program procedure_pointer_58
   use procedure_pointer_58_mod, only: MyType
   use procedure_pointer_58_user, only: check_from_other_module
   implicit none
   type(MyType) :: myobj
   myobj = MyType()
   if (abs(myobj%get() - 4.0) > 1e-6) error stop 100
   call check_from_other_module()
   print *, "ok"
end program procedure_pointer_58
