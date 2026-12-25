c     The main program starts with an assignment to a variable whose
c     name starts with a type and "function"
      realfunctionx = 3
      bytefunctionx = realfunctionx + 0.5
      if (abs(bytefunctionx - 3.5) > 1e-6) error stop 1
      print *, realfunctionx, bytefunctionx
      end
