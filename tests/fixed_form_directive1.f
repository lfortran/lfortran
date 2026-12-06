#define N 1
      program fixed_form_directive1
#if N > 0
      integer i
#elif 1
#else
#endif
#ifndef FOO
#undef N
#include "missing.h"
#pragma omp parallel
#unknown
#
      i = 1 +
#ifdef FOO
     & 2
      print *, i
      end
#endif
