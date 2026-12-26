c     The main program starts with the declaration of a variable whose
c     name consists of the same type and "function"
      byte bytefunction
      bytefunction = 5
      if (bytefunction + 1 /= 6) error stop 1
      print *, bytefunction
      end
