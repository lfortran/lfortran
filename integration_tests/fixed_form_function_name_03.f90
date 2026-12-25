c     The main program starts with a statement function whose name starts
c     with a type and "function"
      bytefunctionx(i) = i*2.5
      if (abs(bytefunctionx(3) - 7.5) > 1e-6) error stop 1
      print *, bytefunctionx(3)
      end
