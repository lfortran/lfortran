program p
  implicit none
  enum, bind(c, name="colors")
    enumerator :: x = 0, y = 7
  end enum
end program
