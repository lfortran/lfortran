/*
 * lfortran_erfc_scaled.h
 *
 * exp(x**2)*erfc(x) of the runtime (lfortran_intrinsics.c). The compiler folds
 * constant expressions with the same function (see lfortran_trig.h, also for
 * the dllexport).
 */

#ifndef LFORTRAN_ERFC_SCALED_H
#define LFORTRAN_ERFC_SCALED_H

#ifdef __cplusplus
extern "C" {
#endif

#ifdef _WIN32
__declspec(dllexport)
#endif
float _lfortran_serfc_scaled(float x);
#ifdef _WIN32
__declspec(dllexport)
#endif
double _lfortran_derfc_scaled(double x);

#ifdef __cplusplus
}
#endif

#endif /* LFORTRAN_ERFC_SCALED_H */
