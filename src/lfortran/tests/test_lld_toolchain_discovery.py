#!/usr/bin/env python3
"""Check built-in ELF LLD self-sufficient linking and opt-in third-party CRT modes.

Verifies:
1. Default linking (`--linker=lld` / default) is completely self-sufficient:
   works with empty CONDA_PREFIX and empty PATH using LFortran's bundled
   `lfortran_crt1.o`, compiler-rt startup objects and builtins, and host
   runtime `libc.so.6`/`libm.so.6` (non-PIE, `-Wl,-pie`, explicit `-lm`/`-lc`,
   runtime variable exponents that actually require `__powidf2` from the archive,
   and `real(16)` arithmetic), also when only `stat()` and `open()` can see the
   host's loader and libc, as under qemu-user.
2. Direct C helper accuracy and ABI tests (`__divdc3`, `__floattidf`,
   `__floattisf`, `__floattixf`, `__mulxc3`).
3. Mixed C and C++ object linking: `atexit`, `at_quick_exit`, the `stat` family,
   `mknod`, exported overrides of bundled glibc wrappers,
   preinit and init constructors running once in non-PIE and PIE,
   legacy `.init`/`.fini` code in executables and shared libraries (except
   RISC-V), explicit DT_INIT overrides, glibc data-start symbols,
   `-lrt`/`-lutil`/`-lresolv`/`-lanl`, exception unwinding with `-lstdc++`,
   dynamic TLS and loader symbols, and `dlopen`/`dlclose` destructor execution.
4. Static linking (`--static`) with default, inferred sysroot, explicit
   `--sysroot`, `--linker-crt=gcc` and `--linker-crt=compiler-rt` (with
   unwinding), and GCC library directories behind an incomplete newer one.
5. Explicit `--sysroot` (valid and malformed/nonexistent), opt-in
   `--linker-crt=gcc` with PATH prefix discovery, and error diagnostics for
   invalid or unsupported flag combinations, including every `--code-model`
   value and dangling linker options; an object file after `--` whose name
   starts with `-` is linked as a file, and a split linker option such as
   `--trace-symbol` takes the next linker argument, never an object file.
"""

import argparse
import glob
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile


FORTRAN_SRC = """\
program hello_lld
    implicit none
    integer :: n
    character(len=32) :: arg
    real(8) :: x, p
    real(16) :: q1, q2, qp
    complex(8) :: z1, z2, zq

    print *, "hello from lld"
    n = command_argument_count()
    if (n >= 1) then
        call get_command_argument(1, arg)
        print *, "arg1=", trim(arg)
    end if
    ! Runtime exponent forces an actual call to __powidf2 in the builtins archive
    x = 2.0d0
    p = x**n + x**(-n)
    if (n == 3) then
        if (abs(p - 8.125d0) > 1.0d-12) error stop 1
    end if
    q1 = 1.5_16
    q2 = 2.5_16
    qp = q1 * q2
    if (abs(qp - 3.75_16) > 1.0e-30_16) error stop 2
    z1 = (1.0d0, 2.0d0)
    z2 = (3.0d0, 4.0d0)
    zq = z1 / z2
    if (abs(real(zq) - 11.0d0/25.0d0) > 1.0d-12) error stop 3
    if (abs(aimag(zq) - 2.0d0/25.0d0) > 1.0d-12) error stop 4
end program
"""

C_BUILTINS_TEST = r"""
#include <fenv.h>
#include <stdint.h>
extern _Complex float __divsc3(float, float, float, float);
extern _Complex double __divdc3(double, double, double, double);
extern double __floattidf(__int128);
extern float __floattisf(__int128);
#if defined(__x86_64__)
extern long double __floattixf(__int128);
extern _Complex long double __mulxc3(long double, long double, long double, long double);
extern _Complex long double __divxc3(long double, long double, long double, long double);
#if defined(__SIZEOF_FLOAT128__) && defined(__linux__)
typedef _Complex float quad_complex __attribute__((mode(TC)));
extern quad_complex __divtc3(__float128, __float128, __float128, __float128);
extern int64_t compare_quad(__float128, __float128) __asm__("__lttf2");
#endif
#elif __LDBL_MANT_DIG__ == 113
extern _Complex long double __divtc3(long double, long double, long double, long double);
#endif
int main(int argc, char **argv) {
    (void)argv;
    __int128 one = 1;
    _Complex double z = __divdc3(0x1p900, 0, 0x1p1023, 0x1p1023);
    int errors = 0;
    if (__real__ z != 0x1p-124 || __imag__ z != -0x1p-124) errors |= 1;
    if (__floattidf((one << 118) + (one << 65) + 1) != 0x1.0000000000001p118) errors |= 2;
    if (__floattisf((one << 64) + (one << 40) + 1) != 0x1.000002p64f) errors |= 4;
#if defined(__x86_64__)
    volatile __int128 v = (one << 70) + 1;
    long double ld = __floattixf(v);
    if (ld != 0x1p70L) errors |= 8;
    _Complex long double zm = __mulxc3(1.0L, 2.0L, 3.0L, 4.0L);
    if (__real__ zm != -5.0L || __imag__ zm != 10.0L) errors |= 16;
#endif
    // The remaining boundary cases exercise LFortran's division adapters,
    // not the platform's libgcc implementations.
    if (argc > 1) return errors;
    float f = 0x1p127f;
    _Complex float w = __divsc3(f, f, f, f);
    if (__real__ w != 1.0f || __imag__ w != 0.0f) errors |= 32;
    w = __divsc3(0x1p-149f, 0x1p-149f, 2, 0x1p-80f);
    if (__real__ w != 0x1p-149f || __imag__ w != 0) return 52;
#if defined(FE_UPWARD) && defined(FE_DOWNWARD)
    if (fesetround(FE_UPWARD)) return 57;
    w = __divsc3(0x1p-149f, 0, 2, 0);
    if (__real__ w != 0x1p-149f) return 58;
    if (fesetround(FE_DOWNWARD)) return 59;
    w = __divsc3(-0x1p-149f, 0, 2, 0);
    if (__real__ w != -0x1p-149f) return 60;
    if (fesetround(FE_TONEAREST)) return 61;
#endif
#if __LDBL_MAX_EXP__ >= 2 * __DBL_MAX_EXP__
    double x = 0x1p1023;
    z = __divdc3(x, x, x, x);
    if (__real__ z != 1.0 || __imag__ z != 0.0) errors |= 64;
    double tiny = 0x1p-1074;
    z = __divdc3(tiny, -tiny, tiny, tiny);
    if (__real__ z != 0.0 || __imag__ z != -1.0) errors |= 128;
#if defined(FE_UNDERFLOW) && defined(FE_INEXACT)
    int flags = FE_UNDERFLOW | FE_INEXACT;
    if (feclearexcept(FE_ALL_EXCEPT)) return 66;
    volatile _Complex double half = __divdc3(tiny, tiny, 2, 2);
    if (__real__ half != 0 || fetestexcept(flags) != flags) return 67;
#endif
    z = __divdc3(tiny, tiny, 2, 0x1p-80);
    if (__real__ z != tiny || __imag__ z != 0) return 53;
    // The exact quotient lies just below the overflow midpoint, but
    // rounding to extended precision first can put it on the midpoint.
    double edge = 0x1.fffffffffffffp1022;
    z = __divdc3(edge, edge, 0.5, 0x1p-55);
    if (__real__ z != __DBL_MAX__) return 54;
    z = __divdc3(edge, -edge, 0.5, 0x1p-55);
    if (__imag__ z != -__DBL_MAX__) return 55;
    z = __divdc3(edge, 0x1.0000000000001p1023, 0.5, 0x1p-55);
    if (__real__ z != __builtin_inf()) return 56;
    z = __divdc3(13*0x1p900, 7*0x1p900, 13*0x1p-300, 7*0x1p-300);
    if (__real__ z != __builtin_inf() || __imag__ z != 0) return 62;
    z = __divdc3(7*0x1p900, -13*0x1p900, 13*0x1p-300, 7*0x1p-300);
    if (__real__ z != 0 || __imag__ z != -__builtin_inf()) return 63;
    z = __divdc3(1, 1, 2731, 0);
    if (__real__ z != 1.0/2731 || __imag__ z != 1.0/2731) return 69;
    z = __divdc3(1, 1, 0, 2731);
    if (__real__ z != 1.0/2731 || __imag__ z != -1.0/2731) return 70;
    z = __divdc3(1, 1, 2731, 2731);
    if (__real__ z != 1.0/2731 || __imag__ z != 0) return 72;
#endif
#if defined(__x86_64__) && defined(__SIZEOF_FLOAT128__) && defined(__linux__)
    __float128 q = 0x1p16383L;
    if (compare_quad(1, q) >= 0) return 47;
    quad_complex qz = __divtc3(q, q, q, q);
    if (__real__ qz != 1 || __imag__ qz != 0) return 41;
    __float128 normal = 0x1p-16382L, divisor = (__float128)0x1p113L - 1;
    qz = __divtc3(normal, 0, divisor, 0);
    if (__real__ qz != normal * 0x1p-112L || __imag__ qz != 0) return 48;
#endif
#if __LDBL_MANT_DIG__ == 64 || __LDBL_MANT_DIG__ == 113
    long double t = 0x1p16383L;
#if __LDBL_MANT_DIG__ == 64
    _Complex long double (*divide)(long double, long double, long double, long double) = __divxc3;
#else
    _Complex long double (*divide)(long double, long double, long double, long double) = __divtc3;
#endif
    _Complex long double r = divide(t, t, t, t);
    if (__real__ r != 1 || __imag__ r != 0) return 42;
    r = divide(t, -t, t, t);
    if (__real__ r != 0 || __imag__ r != -1) return 43;
    r = divide(13, 7, 13, 7);
    if (__imag__ r != 0) return 64;
    // Both products round to one, but their difference is epsilon squared.
    long double eps = __LDBL_EPSILON__;
    r = divide(1+eps, 1, 1, 1-eps);
    if (__imag__ r <= 0 || __imag__ r > eps*eps) return 65;
    r = divide(1, 2, __builtin_infl(), 0);
    if (__real__ r != 0 || __imag__ r != 0) return 44;
    r = divide(1, -2, 0, 0);
    if (__real__ r != __builtin_infl() || __imag__ r != -__builtin_infl()) return 45;
    r = divide(t, __LDBL_DENORM_MIN__, 1, 0);
    if (__real__ r != t || __imag__ r != __LDBL_DENORM_MIN__) return 46;
#if __LDBL_MANT_DIG__ == 64
    long double a = 0xd000000000000006p16320L, c = 0xd000000000000007p-64L;
    r = divide(a, 0, c, 0);
    if (__real__ r != __LDBL_MAX__) return 49;
    r = divide(0, a, 0, c);
    if (__real__ r != __LDBL_MAX__) return 50;
    r = divide(a, 0, c, 0x1p-100L);
    if (__real__ r != __LDBL_MAX__) return 51;
    // The real quotient is just below 1.5 minimum subnormal units.
    r = divide(0xf000000000000001p-16445L, 0, 0xa000000000000001p0L, 1);
    if (__real__ r != __LDBL_DENORM_MIN__) return 68;
    r = divide(0x1p16382L, 0xed00000000000018p16320L,
               0xa400000000000014p-64L, 0xa400000000000014p-65L);
    if (__imag__ r != __LDBL_MAX__) return 71;
    r = divide(0xc000000000000001p-126L, 0xd0ffffffffffffffp-126L,
               0x8000000000000003p16319L, 0xa000000000000000p16318L);
    if (__imag__ r != __LDBL_DENORM_MIN__) return 73;
    r = divide(0xc000000000000007p16320L, 0xd100000000000001p16320L,
               0x8000000000000005p-65L, 0xa000000000000000p-66L);
    if (__imag__ r != __LDBL_MAX__) return 74;
    r = divide(0xbffffffffffffff4p-126L, 0xd0fffffffffffff4p-126L,
               0x8000000000000000p16319L, 0x9ffffffffffffffbp16318L);
    if (__imag__ r != __LDBL_DENORM_MIN__) return 75;
#endif
#endif
    return errors;
}
"""

C_ATEXIT_TEST = r"""
#include <stdlib.h>
static void goodbye(void) {}
int main(void) { return atexit(goodbye); }
"""

C_GLIBC_NONSHARED_TEST = r"""
#include <fcntl.h>
#include <stdlib.h>
#include <sys/stat.h>
#include <unistd.h>

static void done(void) { _Exit(0); }

int main(void) {
    int fd = open(".", O_RDONLY);
    struct stat st;
    struct stat64 st64;
    if (fd < 0) return 1;
    if (stat(".", &st) || !S_ISDIR(st.st_mode)) return 2;
    if (fstat(fd, &st) || lstat(".", &st) || fstatat(fd, ".", &st, 0)) return 3;
    if (stat64(".", &st64) || !S_ISDIR(st64.st_mode)) return 4;
    if (fstat64(fd, &st64) || lstat64(".", &st64) || fstatat64(fd, ".", &st64, 0)) return 5;
    if (mknod("test_mknod_fifo", S_IFIFO | S_IRUSR, 0) || unlink("test_mknod_fifo")) return 6;
    if (mknodat(fd, "test_mknodat_fifo", S_IFIFO | S_IRUSR, 0)
            || unlinkat(fd, "test_mknodat_fifo", 0)) return 7;
    if (close(fd)) return 8;
    if (at_quick_exit(done)) return 9;
    quick_exit(10);
}
"""

C_CTOR_TEST = r"""
static int preinit_calls;
static int init_calls;
static int preinit_calls_at_init;

static void preinit(void) { ++preinit_calls; }
__attribute__((used, section(".preinit_array")))
static void (*const preinit_hook)(void) = preinit;

__attribute__((constructor)) static void init(void) {
    preinit_calls_at_init = preinit_calls;
    ++init_calls;
}

int main(void) {
    if (preinit_calls != 1) return 1;
    if (init_calls != 1) return 2;
    if (preinit_calls_at_init != 1) return 3;
    return 0;
}
"""

C_DATA_START_TEST = r"""
extern char __data_start;
extern char data_start;
int main(void) {
    /* A compiler may assume two distinct extern declarations cannot alias. */
    char *volatile alias = &data_start;
    return &__data_start != alias || __data_start != 0;
}
"""

CPP_EH_TEST = r"""
// Keep an independent reference to the unwinder. A global --defsym=...=0
// workaround for crtbegin would also turn this address into a null pointer.
extern "C" void __register_frame_info(const void *, void *);
static auto volatile register_frames = &__register_frame_info;
void may_throw();
struct X { ~X(); };
void f() { X x; may_throw(); }
void may_throw() { throw 3; }
X::~X() {}
int main() {
    if (!register_frames) return 2;
    try { f(); } catch (int) { return 0; }
    return 1;
}
"""

CPP_DSO_TEST = r"""
extern "C" {
static int *g_flag = nullptr;
void set_flag(int *p) { g_flag = p; }
}
struct Guard {
    ~Guard() { if (g_flag) *g_flag += 1; }
};
static Guard g_guard;
"""

C_DLOPEN_DRIVER = r"""
#include <dlfcn.h>
#include <stdio.h>
int main(int argc, char **argv) {
    if (argc < 2) return 10;
    int flag = 0;
    for (int i = 0; i < 2; i++) {
        void *h = dlopen(argv[1], RTLD_NOW);
        if (!h) { fprintf(stderr, "dlopen: %s\n", dlerror()); return 11; }
        void (*set_flag)(int *) = (void (*)(int *))dlsym(h, "set_flag");
        if (!set_flag) { fprintf(stderr, "dlsym: %s\n", dlerror()); return 12; }
        // An absent symbol or a real definition in libgcc_s is fine.
        // The DSO itself must never export a zero-valued absolute symbol.
        dlerror();
        if (!dlsym(h, "__register_frame_info") && !dlerror()) return 15;
        set_flag(&flag);
        if (dlclose(h) != 0) { fprintf(stderr, "dlclose: %s\n", dlerror()); return 13; }
        if (flag != i + 1) { fprintf(stderr, "flag=%d expected=%d\n", flag, i + 1); return 14; }
    }
    return 0;
}
"""


# Legacy ELF initialization and finalization code in the .init and .fini
# sections. It needs the crti/crtn prologues and epilogues and _init/_fini.
LEGACY_INITFINI_ASM = r"""
#if defined(__x86_64__) || (defined(__riscv) && __riscv_xlen == 64)
#define LEGACY_CALL(f) "call " #f "\n"
#elif defined(__aarch64__)
#define LEGACY_CALL(f) "bl " #f "\n"
#elif defined(__powerpc64__)
#define LEGACY_CALL(f) "bl " #f "\nnop\n"
#endif
__asm__(".section .init,\"ax\",%progbits\n" LEGACY_CALL(legacy_init)
        ".section .fini,\"ax\",%progbits\n" LEGACY_CALL(legacy_fini) ".text\n");
"""

C_LEGACY_INITFINI_TEST = r"""
#include <unistd.h>
static volatile int init_calls;
__attribute__((used)) static void legacy_init(void) { ++init_calls; }
__attribute__((used)) static void legacy_fini(void) { write(1, "legacy fini\n", 12); }
""" + LEGACY_INITFINI_ASM + r"""
int main(void) { return init_calls == 1 ? 0 : 1; }
"""

C_CUSTOM_INIT_TEST = r"""
static volatile int setup_calls;
static volatile int legacy_calls;
void setup(int argc, char **argv, char **envp) {
    if (argc == 2 && argv && argv[1] && argv[1][0] == 'x' && envp) ++setup_calls;
}
#if !defined(__riscv)
__attribute__((used)) static void legacy_init(void) { ++legacy_calls; }
__attribute__((used)) static void legacy_fini(void) {}
""" + LEGACY_INITFINI_ASM + r"""
#else
static volatile int preinit_gp_ok;
static void check_gp(void) {
    unsigned long delta;
    __asm__ volatile(".option push\n.option norelax\nlla %0, __global_pointer$\n"
                     ".option pop\nsub %0, gp, %0" : "=r"(delta));
    preinit_gp_ok = delta == 0;
}
__attribute__((used, section(".preinit_array"))) static void (*preinit)(void) = check_gp;
#endif
int main(void) {
#if defined(__riscv)
    if (!preinit_gp_ok) return 2;
#endif
    return setup_calls == 1 && legacy_calls == 0 ? 0 : 1;
}
"""

C_LEGACY_INITFINI_DSO = r"""
#include <unistd.h>
static volatile int init_calls;
__attribute__((used)) static void legacy_init(void) { ++init_calls; }
__attribute__((used)) static void legacy_fini(void) { write(1, "dso legacy fini\n", 16); }
""" + LEGACY_INITFINI_ASM + r"""
int legacy_init_calls(void) { return init_calls; }
"""

C_LEGACY_INITFINI_DRIVER = r"""
#include <dlfcn.h>
#include <stdio.h>
int main(int argc, char **argv) {
    if (argc < 2) return 10;
    void *h = dlopen(argv[1], RTLD_NOW);
    if (!h) { fprintf(stderr, "dlopen: %s\n", dlerror()); return 11; }
    int (*calls)(void) = (int (*)(void))dlsym(h, "legacy_init_calls");
    if (!calls) return 12;
    if (calls() != 1) return 13;
    fflush(stdout);
    return dlclose(h) == 0 ? 0 : 14;
}
"""

# Functions from the glibc libraries other than libc, libm, libpthread and libdl.
C_GLIBC_LIBS_TEST = r"""
#include <arpa/nameser.h>
#include <netdb.h>
#include <pty.h>
#include <sys/mman.h>
int main(int argc, char **argv) {
    (void)argv;
    if (argc == 42) {
        int m, s;
        ns_msg msg;
        return shm_unlink("") + openpty(&m, &s, 0, 0, 0)
            + ns_initparse((const unsigned char *)"", 0, &msg) + gai_cancel(0);
    }
    return 0;
}
"""

GLIBC_LIBS = {"rt": "librt.so.1", "util": "libutil.so.1",
              "resolv": "libresolv.so.2", "anl": "libanl.so.1"}

C_LOADER_TLS_TEST = r"""
_Thread_local int tls_value = 23;
int read_tls(void) { return tls_value; }
"""

C_LOADER_DEBUG_TEST = r"""
#define _GNU_SOURCE
#include <link.h>
int main(void) { return _r_debug.r_version < 1; }
"""

C_NONSHARED_OVERRIDE_DSO = r"""
#include <sys/types.h>

/* Use the public names even with old glibc headers that inline the wrappers. */
struct stat;
extern int fstat(int, struct stat *);
extern int mknodat(int, const char *, mode_t, dev_t);

int stat(const char *path, struct stat *buf) {
    (void)path;
    return fstat(-1, buf) == -1 ? 37 : 0;
}

int mknod(const char *path, mode_t mode, dev_t dev) {
    return mknodat(-1, path, mode, dev) == -1 ? 38 : 0;
}
"""

C_NONSHARED_OVERRIDE_DRIVER = r"""
#include <dlfcn.h>
#include <stdio.h>
#include <sys/stat.h>

int main(int argc, char **argv) {
    if (argc != 2) return 1;
    void *library = dlopen(argv[1], RTLD_NOW);
    if (!library) {
        fprintf(stderr, "dlopen: %s\n", dlerror());
        return 2;
    }
    int (*override_stat)(const char *, struct stat *) = dlsym(library, "stat");
    int (*override_mknod)(const char *, mode_t, dev_t) = dlsym(library, "mknod");
    struct stat st;
    if (!override_stat || override_stat(".", &st) != 37) return 3;
    if (!override_mknod || override_mknod("", S_IFIFO | 0600, 0) != 38) return 4;
    return dlclose(library) != 0;
}
"""

# Unwind through the frames of a program, including from a static executable.
# Declare the unwinder interface directly: some toolchains ship an <unwind.h>
# that does not declare _Unwind_Backtrace.
C_UNWIND_TEST = r"""
struct _Unwind_Context;
typedef int (*trace_fn)(struct _Unwind_Context *, void *);
extern int _Unwind_Backtrace(trace_fn, void *);
static int count(struct _Unwind_Context *ctx, void *arg) {
    (void)ctx;
    ++*(int *)arg;
    return 0; /* _URC_NO_REASON */
}
__attribute__((noinline)) static int depth3(void) {
    int n = 0;
    _Unwind_Backtrace(count, &n);
    return n;
}
__attribute__((noinline)) static int depth2(void) { return depth3() + 1; }
__attribute__((noinline)) int depth1(void) { return depth2() + 1; }
int main(void) { return depth1() >= 6 ? 0 : 1; }
"""

# qemu-user redirects stat() and open() into QEMU_LD_PREFIX, but passes access()
# through to the machine that runs the emulator, which has neither the target's
# loader nor its libc. Hide the system library directories in the same way.
C_ACCESS_SHIM = r"""
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <sys/syscall.h>
#include <unistd.h>

static int hidden(const char *path) {
    return !strncmp(path, "/lib", 4) || !strncmp(path, "/usr/lib", 8);
}

/* The system call takes no flags. */
int faccessat(int dirfd, const char *path, int mode, int flags) {
    (void)flags;
    if (hidden(path)) {
        errno = ENOENT;
        return -1;
    }
    return syscall(SYS_faccessat, dirfd, path, mode);
}

int access(const char *path, int mode) { return faccessat(AT_FDCWD, path, mode, 0); }
"""


def run_cmd(cmd, cwd, env=None):
    return subprocess.run(
        cmd,
        cwd=cwd,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        universal_newlines=True,
    )


def has_crtbegin(prefix):
    gcc_dir = os.path.join(prefix, "lib", "gcc")
    if not os.path.isdir(gcc_dir):
        return False
    for name in ("crtbeginS.o", "crtbegin.o"):
        if glob.glob(os.path.join(gcc_dir, "*", "*", name)):
            return True
    return False


def find_gcc_prefix():
    candidates = []
    for var in ("CONDA_PREFIX", "PREFIX"):
        val = os.environ.get(var)
        if val:
            candidates.append(val.rstrip("/") or "/")
    for entry in os.environ.get("PATH", "").split(os.pathsep):
        entry = entry.rstrip("/")
        if os.path.isabs(entry) and os.path.basename(entry) == "bin":
            parent = os.path.dirname(entry)
            if parent and parent != "/":
                candidates.append(parent)
    candidates.extend(["/usr/local", "/usr"])
    for prefix in candidates:
        if has_crtbegin(prefix):
            return prefix
    return None


def find_sysroot(real_prefix):
    if real_prefix:
        for hit in glob.glob(os.path.join(real_prefix, "*", "sysroot")):
            if os.path.isdir(hit):
                return hit
    return None


def make_fake_prefix(base_dir, real_prefix):
    fake_prefix = os.path.join(base_dir, "path_toolchain_prefix")
    os.makedirs(os.path.join(fake_prefix, "bin"))
    os.makedirs(os.path.join(fake_prefix, "lib64"))
    os.symlink(os.path.join(real_prefix, "lib"), os.path.join(fake_prefix, "lib"))
    real_gcc_dir = os.path.join(real_prefix, "lib", "gcc")
    for name in os.listdir(real_gcc_dir):
        triple_dir = os.path.join(real_prefix, name)
        if os.path.isdir(triple_dir):
            os.symlink(triple_dir, os.path.join(fake_prefix, name))
    return fake_prefix


def base_env():
    env = os.environ.copy()
    env.pop("PREFIX", None)
    env.pop("LFORTRAN_LINKER", None)
    env.pop("LFORTRAN_LINKER_PATH", None)
    env.pop("LD_LIBRARY_PATH", None)
    return env


def bundle_dir(lfortran):
    return Path(lfortran).parent.parent / "runtime" / "crt"


def check_compiler_rt_layouts(lfortran, cwd, src):
    bundle = bundle_dir(lfortran)
    names = ("clang_rt.crtbegin.o", "clang_rt.crtend.o", "libclang_rt.builtins.a")
    if not all((bundle / name).is_file() for name in names):
        if os.environ.get("LFORTRAN_COMPILER_RT_DIR"):
            return [f"missing staged compiler-rt files under {bundle}"]
        return []  # Non-bundling CMake build.

    # Keep the runtime and modules, remove the staged CRT from the search,
    # and exercise the other layouts independently of the machine's Clang.
    runtime = Path(cwd) / "runtime"
    (runtime / "crt").mkdir(parents=True)
    (runtime / "crt/host-libs").symlink_to(bundle / "host-libs")
    for entry in bundle.parent.iterdir():
        if entry.name != "crt" and entry.is_file():
            (runtime / entry.name).symlink_to(entry)

    prefix = Path(cwd) / "toolchain"
    arch = os.uname().machine
    target = "powerpc64le" if arch == "ppc64le" else arch
    clang = prefix / "lib/clang"
    incomplete = clang / "23/lib/linux"
    incomplete.mkdir(parents=True)
    (incomplete / names[0]).symlink_to(bundle / names[0])
    failures = []
    # Each successive complete installation should win over the previous one.
    for label, directory, suffix, env in (
        ("triple", clang / "9/lib" / f"{target}-unknown-linux-gnu", "", {"PREFIX": str(prefix)}),
        ("clang", clang / "22/lib/linux", "-" + arch, {"PATH": str(prefix / "bin")}),
        ("package", prefix / "lib/lfortran/crt", "", {"CONDA_PREFIX": str(prefix)}),
        ("bundle", runtime / "crt", "", {"CONDA_PREFIX": str(prefix)}),
    ):
        directory.mkdir(parents=True, exist_ok=True)
        expected = []
        for name in names:
            stem, ext = os.path.splitext(name)
            path = directory / (stem + suffix + ext)
            path.symlink_to(bundle / name)
            if name == "clang_rt.crtbegin.o" and (runtime / "lfortran_crtbegin.o").exists():
                expected.append(str(runtime / "lfortran_crtbegin.o"))
            else:
                expected.append(str(path))
        env["LFORTRAN_RUNTIME_LIBRARY_DIR"] = str(runtime)
        exe = os.path.join(cwd, "hello_" + label)
        p = run_cmd([lfortran, "--no-color", "-v", src, "-o", exe], cwd, env=env)
        if p.returncode or not all(path in p.stdout for path in expected):
            failures.append(f"{label}: expected compiler-rt from {directory}:\n{p.stdout}")
            continue
        r = run_cmd([exe, label, "two", "three"], cwd, env={})
        if r.returncode or "hello from lld" not in r.stdout:
            failures.append(f"{label}: run failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_self_sufficient(lfortran, cwd, src, exe_name, extra_flags, label, link_env=None):
    failures = []
    exe = os.path.join(cwd, exe_name)
    bare_env = {}
    cmd = [lfortran, "--no-color", "-v"] + extra_flags + [src, "-o", exe]
    p = run_cmd(cmd, cwd, env=link_env or bare_env)
    if p.returncode != 0:
        failures.append(f"{label}: compile failed ({p.returncode}):\n{p.stdout}")
        return failures

    # Outside Pixi a build can rely entirely on the system GCC installation.
    if not (bundle_dir(lfortran) / "libclang_rt.builtins.a").exists() and "-lgcc" in p.stdout:
        expected_files = ("crtbegin", "crtend", "-lc")
        forbidden_files = ("libclang_rt.builtins", "/crt/host-libs")
    else:
        crtbegin = ("lfortran_crtbegin.o" if (bundle_dir(lfortran).parent / "lfortran_crtbegin.o").exists()
                    else "clang_rt.crtbegin")
        expected_files = ("lfortran_crt1.o", crtbegin, "clang_rt.crtend",
                          "libclang_rt.builtins", "liblfortran_nonshared.a", "libc.so.6",
                          "/crt/host-libs")
        forbidden_files = ("/crtbegin.o", "/crtbeginS.o", "-lgcc", "/Scrt1.o", "/crt1.o")
    for expected in expected_files:
        if expected not in p.stdout:
            failures.append(
                f"{label}: expected {expected} in verbose link output:\n{p.stdout}"
            )
    for forbidden in forbidden_files:
        if forbidden in p.stdout:
            failures.append(
                f"{label}: unexpected third-party {forbidden} in default self-sufficient link:\n{p.stdout}"
            )

    if os.uname().machine == "riscv64" and shutil.which("llvm-readelf"):
        tags = run_cmd(["llvm-readelf", "-d", exe], cwd, env=base_env())
        if tags.returncode or re.search(r"\((?:INIT|FINI)\)", tags.stdout):
            failures.append(f"{label}: unexpected legacy RISC-V DT_INIT/DT_FINI:\n{tags.stdout}")

    r = run_cmd([exe, "self_sufficient_ok", "two", "three"], cwd, env=bare_env)
    if r.returncode != 0 or "hello from lld" not in r.stdout or "arg1=self_sufficient_ok" not in r.stdout:
        failures.append(f"{label}: run failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_host_without_access(lfortran, cwd, src, env):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    # Without the bundled compiler-rt the link needs the system GCC, whose
    # libraries LLD itself looks up with access().
    if not cc or not (bundle_dir(lfortran) / "libclang_rt.builtins.a").is_file():
        return []
    obj, p = compile_c(cc, cwd, env, "access_shim", C_ACCESS_SHIM)
    shim = os.path.join(cwd, "libaccess_shim.so")
    if not p.returncode:
        p = run_cmd([cc, "-shared", obj, "-o", shim], cwd, env=env)
    if p.returncode:
        return [f"access() shim build failed:\n{p.stdout}"]
    # Preload the shim into the compiler only, not into the linked program.
    return check_self_sufficient(
        lfortran, cwd, src, "hello_without_access", [],
        "default self-sufficient (host hidden from access())",
        link_env={"LD_PRELOAD": shim},
    )


def check_bundled_library_search(lfortran, cwd, src):
    if not (bundle_dir(lfortran) / "libclang_rt.builtins.a").is_file():
        return []

    failures = []
    target = os.uname().machine.replace("ppc64le", "powerpc64le")
    prefix = Path(cwd) / "private_toolchain"
    gcc_lib = prefix / "lib/gcc" / f"{target}-conda-linux-gnu" / "15.3.0"
    other_target = "aarch64" if target == "x86_64" else "x86_64"
    other_gcc_lib = prefix / "lib/gcc" / f"{other_target}-conda-linux-gnu" / "99.0.0"
    x32 = prefix / "lib/gcc/x86_64-linux-gnux32/99"
    # Incomplete newer installations must not hide the complete one: an empty
    # directory is skipped, and a partial one is searched before it.
    incomplete_gcc_lib = gcc_lib.parent / "16.0.0"
    partial_gcc_lib = gcc_lib.parent / "17.0.0"
    for directory in (gcc_lib, other_gcc_lib, x32, incomplete_gcc_lib, partial_gcc_lib):
        directory.mkdir(parents=True)
    (x32 / "libgcc.a").write_bytes(b"!<arch>\n")
    (x32 / "liblf_gcc_private.a").write_text("wrong ABI")
    (partial_gcc_lib / "libgcc.a").write_bytes(b"!<arch>\n")
    (gcc_lib / "libgcc.a").write_bytes(b"!<arch>\n")
    (other_gcc_lib / "libgcc.a").write_bytes(b"!<arch>\n")
    (gcc_lib / "liblf_gcc_private.a").write_bytes(b"!<arch>\n")
    (other_gcc_lib / "liblf_gcc_private.a").write_text("wrong target")

    addon = Path(cwd) / "project/sysroot/addon"
    addon.mkdir(parents=True)
    (addon / "liblf_gcc_proxy.so").write_text("INPUT(-llf_gcc_private)\n")
    for label, flags in (
        ("gcc_private", ["-llf_gcc_private"]),
        ("gcc_private_via_script", [f"-L{addon}", "-llf_gcc_proxy"]),
    ):
        exe = os.path.join(cwd, label)
        p = run_cmd(
            [lfortran, "--no-color", "-v", src, *flags, "-o", exe],
            cwd,
            env={"CONDA_PREFIX": str(prefix)},
        )
        if (p.returncode or f"-L{gcc_lib} " not in p.stdout or str(other_gcc_lib) in p.stdout or str(x32) in p.stdout
                or str(incomplete_gcc_lib) in p.stdout or f"-L{partial_gcc_lib} " not in p.stdout):
            failures.append(f"{label}: expected matching GCC library directory:\n{p.stdout}")
        if "--sysroot=" in p.stdout:
            failures.append(f"{label}: inferred a sysroot without C startup files:\n{p.stdout}")

    # A sysroot with startup objects directly in lib64 must not search a
    # sibling lib directory. Provide an archive there and check that LLD
    # cannot find it. The placeholder CRT inputs suffice for this lookup.
    root = Path(cwd) / "isolated/sysroot"
    crt = root / "lib64"
    crt.mkdir(parents=True)
    for name in ("crt1.o", "crti.o", "crtn.o"):
        (crt / name).write_bytes(b"!<arch>\n")
    outside = root.parent / "lib"
    # A matching private GCC directory must not expose all of its prefix.
    (outside / "gcc" / f"{target}-linux-gnu" / "15").mkdir(parents=True)
    (outside / "gcc" / f"{target}-linux-gnu" / "15" / "libgcc.a").write_bytes(b"!<arch>\n")
    (outside / "liblf_outside_sysroot.a").write_bytes(b"!<arch>\n")
    p = run_cmd(
        [lfortran, "--no-color", "-v", src, f"--sysroot={root}",
         "-llf_outside_sysroot", "-o", os.path.join(cwd, "isolated_sysroot")],
        cwd,
        env={},
    )
    if p.returncode == 0 or "unable to find library -llf_outside_sysroot" not in p.stdout:
        failures.append(f"expected sysroot library lookup to stay inside {root}:\n{p.stdout}")

    # No GCC startup files in or beside this sysroot. An unrelated GCC on
    # PATH must not silently provide them, even with a matching architecture.
    (prefix / "bin").mkdir()
    for name in ("crtbegin.o", "crtend.o"):
        (gcc_lib / name).write_bytes(b"!<arch>\n")
    # A sibling triple with the same architecture must not provide either
    # the startup objects or a fallback -L directory for the selected target.
    sibling = prefix / "lib/gcc" / f"{target}-linux-gnu" / "98"
    sibling.mkdir(parents=True)
    for name in ("crtbegin.o", "crtend.o"):
        (sibling / name).write_bytes(b"!<arch>\n")
    adjacent = prefix / gcc_lib.parent.name / "sysroot"
    adjacent.parent.mkdir()
    adjacent.symlink_to(root, target_is_directory=True)
    p = run_cmd([lfortran, "-v", "--linker-crt=gcc", f"--sysroot={adjacent}", src,
                 "-o", os.path.join(cwd, "selected_triple")], cwd, env={})
    if (f"{gcc_lib}/crtbegin.o " not in p.stdout or str(sibling) in p.stdout
            or str(x32) in p.stdout or "unable to find library -lc" not in p.stdout):
        failures.append(f"expected only the sysroot's GCC triple:\n{p.stdout}")
    musl = prefix / "lib/gcc" / f"{target}-alpine-linux-musl" / "14"
    musl.mkdir(parents=True)
    for name in ("crtbegin.o", "crtend.o"):
        (musl / name).write_bytes(b"!<arch>\n")
    musl_root = prefix / "sysroot"
    gnu_crt = musl_root / "usr/lib" / f"{target}-linux-gnu"
    gnu_crt.mkdir(parents=True)
    (musl_root / "lib64").symlink_to(crt, target_is_directory=True)
    for name in ("crt1.o", "crti.o", "crtn.o", "libc.a"):
        (gnu_crt / name).write_text("wrong libc")
    p = run_cmd([lfortran, "-v", "--static", f"--target={target}-unknown-linux-musl",
                 f"--sysroot={prefix}/sysroot", src, "-llf_missing",
                 "-o", os.path.join(cwd, "musl_static")], cwd, env={})
    if (f"{musl}/crtbegin.o " not in p.stdout or str(sibling) in p.stdout
            or f"{musl_root}/lib64/crt1.o " not in p.stdout or str(gnu_crt) in p.stdout
            or str(gcc_lib) in p.stdout or "unable to find library -llf_missing" not in p.stdout):
        failures.append(f"expected only musl GCC and libc for a static musl target:\n{p.stdout}")
    (prefix / "local").mkdir()
    for path in (prefix / "local/target", prefix / "local/sysroot", prefix / "target"):
        path.symlink_to(root, target_is_directory=True)
    for target_root in (root, prefix / "local/target", prefix / "local/sysroot", prefix / "target"):
        for flag in ("--linker-crt=gcc", "--static"):
            p = run_cmd([lfortran, "--no-color", flag, f"--sysroot={target_root}", src,
                         "-o", os.path.join(cwd, "isolated_gcc")], cwd,
                        env={"PATH": str(prefix / "bin")})
            if not p.returncode or "could not find a GCC library directory" not in p.stdout:
                failures.append(f"{flag}: expected no unrelated GCC fallback for {target_root}:\n{p.stdout}")

    # With an explicit sysroot, only the compiler's own runtime should be
    # linked from its installation directory, even when target libc is absent.
    runtime = Path(cwd) / "runtime_with_host_libraries"
    runtime.mkdir()
    for entry in bundle_dir(lfortran).parent.iterdir():
        if entry.name not in ("crt", "libc.so", "libomp.a", "libomp.so", "liblf_unrelated_runtime_lib.a"):
            (runtime / entry.name).symlink_to(entry)
    (runtime / "crt").mkdir()
    for entry in bundle_dir(lfortran).iterdir():
        if entry.name.startswith(("clang_rt.", "libclang_rt.")):
            (runtime / "crt" / entry.name).symlink_to(entry)
    for directory in (runtime, runtime / "crt"):
        (directory / "libc.so").write_bytes(b"!<arch>\n")
        (directory / "liblf_unrelated_runtime_lib.a").write_bytes(b"!<arch>\n")
    (runtime / "libomp.a").write_bytes(b"!<arch>\n")
    for flags in ([], ["--openmp"], ["--linker-crt=compiler-rt"]):
        p = run_cmd(
            [lfortran, "--no-color", "-v", *flags, src, f"--sysroot={root}",
             "-llf_unrelated_runtime_lib", "-o", os.path.join(cwd, "isolated_runtime")],
            cwd,
            env={"LFORTRAN_RUNTIME_LIBRARY_DIR": str(runtime)},
        )
        if (p.returncode == 0 or "unable to find library -llf_unrelated_runtime_lib" not in p.stdout
                or "unable to find library -lc" not in p.stdout
                or f"{runtime}/liblfortran_runtime.so " not in p.stdout
                or ("--openmp" in flags and f"{runtime}/libomp.a " not in p.stdout)):
            failures.append(f"expected isolated runtime lookup with {flags}:\n{p.stdout}")

    return failures


def check_path_prefix(lfortran, cwd, fake_prefix, env):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc:
        return []
    impl, p = compile_c(cc, cwd, base_env(), "prefix_lib", "int lf_project(void) { return 42; }")
    caller, q = compile_c(cc, cwd, base_env(), "prefix_main",
                          "extern int lf_project(void); int main(void) { return lf_project() != 42; }")
    if p.returncode or q.returncode:
        return [f"PATH prefix input compilation failed:\n{p.stdout}{q.stdout}"]
    # lib64 belongs to this fixture. Its lib directory links to the real environment.
    lib = Path(fake_prefix) / "lib64/liblf_project.so"
    p = run_cmd([lfortran, "--shared", impl, "-o", lib], cwd, env=env)
    if p.returncode:
        return [f"PATH prefix library link failed:\n{p.stdout}"]
    exe = Path(cwd) / "prefix_main"
    p = run_cmd([lfortran, "-v", caller, "-llf_project", "-o", exe], cwd, env=env)
    if p.returncode or f"-rpath {lib.parent} " not in p.stdout:
        return [f"default link did not use the GCC prefix on PATH:\n{p.stdout}"]
    r = run_cmd([exe], cwd, env={})
    return [] if not r.returncode else [f"PATH prefix executable failed ({r.returncode}):\n{r.stdout}"]


def check_gcc_crt_mode(lfortran, cwd, src, exe_name, env, fake_prefix, label, explicit=True):
    failures = []
    exe = os.path.join(cwd, exe_name)
    flags = ["--linker-crt=gcc"] if explicit else []
    p = run_cmd(
        [lfortran, "--no-color", "-v", "--linker=lld", *flags, src, "-o", exe],
        cwd,
        env=env,
    )
    if p.returncode != 0:
        failures.append(f"{label}: compile failed ({p.returncode}):\n{p.stdout}")
        return failures

    if "/crt/host-libs" in p.stdout:
        failures.append(f"{label}: unexpected host fallback in GCC link:\n{p.stdout}")
    expected_gcc = os.path.join(fake_prefix, "lib", "gcc") + os.sep
    expected_lib = os.path.join(fake_prefix, "lib")
    expected_lib64 = os.path.join(fake_prefix, "lib64")
    if expected_gcc not in p.stdout:
        failures.append(
            f"{label}: expected crtbegin under {expected_gcc} in verbose link output:\n{p.stdout}"
        )
    for lib_dir in (expected_lib, expected_lib64):
        if f"-L{lib_dir}" not in p.stdout:
            failures.append(
                f"{label}: expected -L{lib_dir} in verbose link output:\n{p.stdout}"
            )
        if f"-rpath {lib_dir}" not in p.stdout:
            failures.append(
                f"{label}: expected -rpath {lib_dir} in verbose link output:\n{p.stdout}"
            )
        if f"-rpath-link {lib_dir}" not in p.stdout:
            failures.append(
                f"{label}: expected -rpath-link {lib_dir} in verbose link output:\n{p.stdout}"
            )
    if "-rpath /lib " in p.stdout:
        failures.append(
            f"{label}: unexpected '-rpath /lib' from empty CONDA_PREFIX:\n{p.stdout}"
        )

    r = run_cmd([exe, "gcc_crt_ok", "two", "three"], cwd, env=env)
    if r.returncode != 0 or "hello from lld" not in r.stdout or "arg1=gcc_crt_ok" not in r.stdout:
        failures.append(f"{label}: run failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_c_and_cpp_interop(lfortran, cwd, env):
    failures = []
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    cxx = shutil.which("c++") or shutil.which("g++") or shutil.which("clang++")
    if not cc:
        return failures

    # 1. Direct C builtins accuracy test (__divdc3, __floattidf, __floattisf, __floattixf, __mulxc3)
    builtins_c = os.path.join(cwd, "test_builtins.c")
    builtins_o = os.path.join(cwd, "test_builtins.o")
    builtins_exe = os.path.join(cwd, "test_builtins")
    with open(builtins_c, "w") as f:
        f.write(C_BUILTINS_TEST)
    p = run_cmd([cc, "-fPIC", "-fno-builtin", "-c", builtins_c, "-o", builtins_o], cwd, env=env)
    if p.returncode != 0:
        failures.append(f"builtins C compile failed:\n{p.stdout}")
    else:
        p = run_cmd([lfortran, "--no-color", "-v", builtins_o, "-o", builtins_exe], cwd, env={})
        if p.returncode != 0:
            failures.append(f"builtins C link failed:\n{p.stdout}")
        elif "liblfortran_runtime_div.a" not in p.stdout and " -lgcc " not in p.stdout:
            failures.append(f"no division runtime in verbose link:\n{p.stdout}")
        else:
            args = [] if "liblfortran_runtime_div.a" in p.stdout else ["gcc"]
            r = run_cmd([builtins_exe, *args], cwd, env={})
            if r.returncode != 0:
                failures.append(f"builtins C accuracy check failed (rc={r.returncode}):\n{r.stdout}")

    # 2. C wrappers for direct links to libc.so.6.
    nonshared_c = os.path.join(cwd, "test_glibc_nonshared.c")
    nonshared_o = os.path.join(cwd, "test_glibc_nonshared.o")
    nonshared_exe = os.path.join(cwd, "test_glibc_nonshared")
    with open(nonshared_c, "w") as f:
        f.write(C_GLIBC_NONSHARED_TEST)
    p = run_cmd([cc, "-D_GNU_SOURCE", "-fPIC", "-O0", "-c", nonshared_c, "-o", nonshared_o], cwd, env=env)
    if p.returncode != 0:
        failures.append(f"glibc wrapper C compile failed:\n{p.stdout}")
    else:
        p = run_cmd([lfortran, "--no-color", nonshared_o, "-o", nonshared_exe], cwd, env={})
        if p.returncode != 0:
            failures.append(f"glibc wrapper C link failed:\n{p.stdout}")
        else:
            r = run_cmd([nonshared_exe], cwd, env={})
            if r.returncode != 0:
                failures.append(f"glibc wrapper C run failed ({r.returncode}):\n{r.stdout}")

    atexit_c = os.path.join(cwd, "test_atexit.c")
    atexit_o = os.path.join(cwd, "test_atexit.o")
    atexit_exe = os.path.join(cwd, "test_atexit")
    with open(atexit_c, "w") as f:
        f.write(C_ATEXIT_TEST)
    p = run_cmd([cc, "-fPIC", "-c", atexit_c, "-o", atexit_o], cwd, env=env)
    if p.returncode == 0:
        p = run_cmd([lfortran, "--no-color", atexit_o, "-o", atexit_exe], cwd, env={})
        if p.returncode != 0:
            failures.append(f"C atexit link failed:\n{p.stdout}")
        else:
            r = run_cmd([atexit_exe], cwd, env={})
            if r.returncode != 0:
                failures.append(f"C atexit run failed ({r.returncode}):\n{r.stdout}")

    # 3. Preinit and init constructors run once, in order, in non-PIE and PIE.
    ctor_c = os.path.join(cwd, "test_ctor.c")
    ctor_o = os.path.join(cwd, "test_ctor.o")
    with open(ctor_c, "w") as f:
        f.write(C_CTOR_TEST)
    p = run_cmd([cc, "-fPIC", "-c", ctor_c, "-o", ctor_o], cwd, env=env)
    if p.returncode != 0:
        failures.append(f"C constructor compile failed:\n{p.stdout}")
    else:
        for mode_label, flags in (("non-PIE", []), ("PIE", ["-Wl,-pie"])):
            ctor_exe = os.path.join(cwd, f"test_ctor_{mode_label}")
            p = run_cmd([lfortran, "--no-color"] + flags + [ctor_o, "-o", ctor_exe], cwd, env={})
            if p.returncode != 0:
                failures.append(f"C constructor ({mode_label}) link failed:\n{p.stdout}")
            else:
                r = run_cmd([ctor_exe], cwd, env={})
                if r.returncode != 0:
                    failures.append(f"C constructor ({mode_label}) failed (rc={r.returncode}):\n{r.stdout}")

    # 4. C++ exception unwinding (-lstdc++) and shared library dlopen/dlclose destructor
    if cxx:
        eh_cpp = os.path.join(cwd, "test_eh.cpp")
        eh_o = os.path.join(cwd, "test_eh.o")
        eh_exe = os.path.join(cwd, "test_eh")
        with open(eh_cpp, "w") as f:
            f.write(CPP_EH_TEST)
        p = run_cmd([cxx, "-fPIC", "-O0", "-c", eh_cpp, "-o", eh_o], cwd, env=env)
        if p.returncode == 0:
            p = run_cmd([lfortran, "--no-color", eh_o, "-lstdc++", "-o", eh_exe], cwd, env=env)
            if p.returncode != 0:
                failures.append(f"C++ exception link failed:\n{p.stdout}")
            else:
                r = run_cmd([eh_exe], cwd, env=env)
                if r.returncode != 0:
                    failures.append(f"C++ exception run failed ({r.returncode}):\n{r.stdout}")

        dso_cpp = os.path.join(cwd, "test_dso.cpp")
        dso_o = os.path.join(cwd, "test_dso.o")
        dso_so = os.path.join(cwd, "libtest_dso.so")
        drv_c = os.path.join(cwd, "test_dlopen.c")
        drv_o = os.path.join(cwd, "test_dlopen.o")
        drv_exe = os.path.join(cwd, "test_dlopen")
        with open(dso_cpp, "w") as f:
            f.write(CPP_DSO_TEST)
        with open(drv_c, "w") as f:
            f.write(C_DLOPEN_DRIVER)
        p1 = run_cmd([cxx, "-fPIC", "-c", dso_cpp, "-o", dso_o], cwd, env=env)
        p2 = run_cmd([cc, "-fPIC", "-c", drv_c, "-o", drv_o], cwd, env=env)
        if p1.returncode == 0 and p2.returncode == 0:
            p = run_cmd([lfortran, "--no-color", "--shared", dso_o, "-lstdc++", "-o", dso_so], cwd, env=env)
            if p.returncode != 0:
                failures.append(f"shared library link failed:\n{p.stdout}")
            else:
                p = run_cmd([lfortran, "--no-color", drv_o, "-ldl", "-o", drv_exe], cwd, env=env)
                if p.returncode != 0:
                    failures.append(f"dlopen driver link failed:\n{p.stdout}")
                else:
                    r = run_cmd([drv_exe, dso_so], cwd, env=env)
                    if r.returncode != 0:
                        failures.append(f"shared library dlopen/dlclose destructor failed ({r.returncode}):\n{r.stdout}")
    return failures


def compile_c(cc, cwd, env, name, source, flags=()):
    c_file = os.path.join(cwd, name + ".c")
    obj = os.path.join(cwd, name + ".o")
    with open(c_file, "w") as f:
        f.write(source)
    p = run_cmd([cc, "-fPIC", "-O0", *flags, "-c", c_file, "-o", obj], cwd, env=env)
    return obj, p


def check_implicit_libraries(lfortran, cwd, env, sysroot):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc:
        return []
    impl, p = compile_c(cc, cwd, env, "vendor", "int vendor_extension(void) { return 42; }")
    obj, q = compile_c(cc, cwd, env, "vendor_main",
                       "extern int vendor_extension(void); int main(void) { return vendor_extension() != 42; }")
    if p.returncode or q.returncode:
        return [f"vendor library input compilation failed:\n{p.stdout}{q.stdout}"]
    failures = []
    for name, soname in (("m", "libm.so.6"), ("c", "libc.so.6")):
        directory = Path(cwd) / f"vendor_{name}"
        directory.mkdir()
        (directory / f"lib{name}.so").write_text(f'INPUT("{impl}" -l:{soname})\n')
        for flag in (f"-L{directory}", f"-Wl,-L,{directory}", f"-Wl,-L,={directory}"):
            exe = directory / "test"
            p = run_cmd([lfortran, "--no-color", obj, flag, "-o", exe], cwd, env={})
            if p.returncode:
                failures.append(f"implicit -l{name} link with {flag} failed:\n{p.stdout}")
                continue
            r = run_cmd([exe], cwd, env={})
            if r.returncode:
                failures.append(f"implicit -l{name} executable failed ({r.returncode}):\n{r.stdout}")
    if (bundle_dir(lfortran) / "libclang_rt.builtins.a").is_file():
        vendor = Path(cwd) / "vendor_gcc"
        vendor.mkdir()
        (vendor / "libgcc.a").write_text(f'INPUT("{impl}")\n')
        exe = vendor / "test"
        for flag in (f"-L{vendor}", f"-Wl,-L,{vendor}"):
            p = run_cmd([lfortran, obj, flag, "-o", exe], cwd, env={})
            if not p.returncode:
                p = run_cmd([exe], cwd, env={})
            if p.returncode:
                failures.append(f"implicit libgcc.a with {flag} failed:\n{p.stdout}")
        if sysroot:
            p = run_cmd([lfortran, "--linker-crt=compiler-rt", f"--sysroot={sysroot}",
                         obj, f"-L{vendor}", "-o", exe], cwd, env={})
            if not p.returncode or "undefined symbol: vendor_extension" not in p.stdout:
                failures.append(f"explicit compiler-rt should not add libgcc.a:\n{p.stdout}")
    if sysroot:
        host = Path(cwd) / "host_omp"
        (host / "lib").mkdir(parents=True)
        (host / "lib/libomp.so").write_text("wrong OpenMP library")
        vendor = Path(cwd) / "vendor_omp"
        vendor.mkdir()
        (vendor / "libomp.a").write_text(f'INPUT("{impl}")\n')
        for flag in (f"-L{vendor}", f"-Wl,-L,{vendor}"):
            exe = vendor / "test"
            p = run_cmd([lfortran, "--openmp", f"--sysroot={sysroot}", obj, flag, "-o", exe],
                        cwd, env={"OpenMP_ROOT": str(host)})
            if p.returncode or run_cmd([exe], cwd, env={}).returncode:
                failures.append(f"explicit sysroot ignored OpenMP override {flag}:\n{p.stdout}")
    # The loader must find the configured OpenMP DSO even if the same
    # directory is also supplied via a different spelling in -L.
    omp = Path(cwd) / "configured_omp"
    omp.mkdir()
    p = run_cmd([cc, "-shared", impl, "-Wl,-soname,libomp.so.77",
                 "-o", omp / "libomp.so.77"], cwd, env=env)
    if p.returncode:
        return failures + [f"OpenMP test library build failed:\n{p.stdout}"]
    (omp / "libomp.so").symlink_to("libomp.so.77")
    alias = Path(cwd) / "omp_alias"
    alias.symlink_to(omp, target_is_directory=True)
    link_dir = Path(cwd) / "omp_link"
    link_dir.mkdir()
    (link_dir / "libomp.so").symlink_to(omp / "libomp.so")
    for path in (f"{omp}/", str(alias), str(link_dir)):
        exe = Path(cwd) / "configured_omp_test"
        p = run_cmd([lfortran, "--openmp", obj, f"-L{path}", "-o", exe], cwd,
                    env={"LFORTRAN_OPENMP_LIB_DIR": str(omp)})
        if not p.returncode:
            p = run_cmd([exe], cwd, env={})
        if p.returncode:
            failures.append(f"OpenMP library not usable with -L{path}:\n{p.stdout}")
    return failures


def host_has_c_startup():
    # The host directories --linker-crt=compiler-rt searches for the C
    # startup files when there is no sysroot.
    dirs = glob.glob("/usr/lib/*-linux-gnu*") + glob.glob("/lib/*-linux-gnu*")
    dirs += ["/usr/lib64", "/usr/lib", "/lib64", "/lib"]
    return any(os.path.isfile(os.path.join(d, "crti.o"))
               and (os.path.isfile(os.path.join(d, "Scrt1.o"))
                    or os.path.isfile(os.path.join(d, "crt1.o")))
               for d in dirs)


def check_gcc_s_script(lfortran, cwd, src):
    # A GCC toolchain (a conda environment's lib, say) installs libgcc_s.so
    # as a linker script that also needs libgcc.a. A -L to such a directory
    # must not break a link that has no libgcc.a.
    failures = []
    directory = Path(cwd) / "gcc_s_script"
    directory.mkdir()
    (directory / "libgcc_s.so").write_text(
        "/* GNU ld script */\nGROUP ( libgcc_s.so.1 -lgcc )\n")
    crts = [[]]
    # Without a sysroot compiler-rt needs the host's C startup files, which a
    # Pixi-only container does not have. A sysroot would not do: its GCC
    # directory has the libgcc.a that hides a wrong -lgcc_s.
    if host_has_c_startup():
        crts.append(["--linker-crt=compiler-rt"])
    for crt in crts:
        name = " ".join(crt) or "default"
        exe = directory / f"test_{len(crt)}"
        p = run_cmd([lfortran, "--no-color", *crt, src, f"-L{directory}", "-o", exe],
                    cwd, env={})
        if p.returncode:
            failures.append(f"link ({name}) with a libgcc_s.so script in -L failed:\n{p.stdout}")
            continue
        r = run_cmd([exe], cwd, env={})
        if r.returncode or "hello from lld" not in r.stdout:
            failures.append(f"link ({name}) with a libgcc_s.so script in -L: run failed:\n{r.stdout}")
    return failures


def check_split_stack(lfortran, cwd, env, sysroot):
    gcc = shutil.which("gcc")
    if not gcc or os.uname().machine != "x86_64":
        return []
    obj, p = compile_c(gcc, cwd, env, "split_stack", """
int main(void) {
    volatile char buffer[4096];
    buffer[0] = 0;
    return buffer[0];
}
""", ["-fsplit-stack"])
    if p.returncode:
        if "not supported" in p.stdout or "unrecognized command-line option" in p.stdout:
            return []
        return [f"split-stack compile failed:\n{p.stdout}"]
    failures = []
    exe = os.path.join(cwd, "split_stack")
    cases = [[]]
    if sysroot:
        cases.append([f"--sysroot={sysroot}"])
    for flags in cases:
        p = run_cmd([lfortran, "--no-color", *flags, obj, "-o", exe], cwd, env=env)
        if p.returncode:
            failures.append(f"split-stack link with {flags} failed:\n{p.stdout}")
            continue
        r = run_cmd([exe], cwd, env=env)
        if r.returncode:
            failures.append(f"split-stack run with {flags} failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_legacy_initfini(lfortran, cwd, env):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc or os.uname().machine not in ("x86_64", "aarch64", "ppc64le"):
        return []
    failures = []
    obj, p = compile_c(cc, cwd, env, "test_legacy_initfini", C_LEGACY_INITFINI_TEST)
    if p.returncode:
        return [f"legacy .init/.fini C compile failed:\n{p.stdout}"]
    for mode_label, flags in (("non-PIE", []), ("PIE", ["-Wl,-pie"])):
        exe = os.path.join(cwd, f"test_legacy_initfini_{mode_label}")
        p = run_cmd([lfortran, "--no-color", *flags, obj, "-o", exe], cwd, env={})
        if p.returncode:
            failures.append(f"legacy .init/.fini ({mode_label}) link failed:\n{p.stdout}")
            continue
        r = run_cmd([exe], cwd, env={})
        if r.returncode or r.stdout.count("legacy fini") != 1:
            failures.append(f"legacy .init/.fini ({mode_label}) failed (rc={r.returncode}):\n{r.stdout}")

    dso_obj, p1 = compile_c(cc, cwd, env, "test_legacy_initfini_dso", C_LEGACY_INITFINI_DSO)
    drv_obj, p2 = compile_c(cc, cwd, env, "test_legacy_initfini_driver", C_LEGACY_INITFINI_DRIVER)
    if p1.returncode or p2.returncode:
        return failures + [f"legacy .init/.fini DSO compile failed:\n{p1.stdout}{p2.stdout}"]
    dso = os.path.join(cwd, "libtest_legacy_initfini.so")
    drv = os.path.join(cwd, "test_legacy_initfini_driver")
    p = run_cmd([lfortran, "--no-color", "--shared", dso_obj, "-o", dso], cwd, env={})
    p2 = run_cmd([lfortran, "--no-color", drv_obj, "-ldl", "-o", drv], cwd, env={})
    if p.returncode or p2.returncode:
        return failures + [f"legacy .init/.fini DSO link failed:\n{p.stdout}{p2.stdout}"]
    r = run_cmd([drv, dso], cwd, env={})
    if r.returncode or r.stdout.count("dso legacy fini") != 1:
        failures.append(f"legacy .init/.fini in a shared library failed (rc={r.returncode}):\n{r.stdout}")
    return failures


def check_custom_init(lfortran, cwd, env):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc or os.uname().machine not in ("x86_64", "aarch64", "ppc64le", "riscv64"):
        return []
    obj, p = compile_c(cc, cwd, env, "test_custom_init", C_CUSTOM_INIT_TEST)
    if p.returncode:
        return [f"custom DT_INIT C compile failed:\n{p.stdout}"]
    failures = []
    for mode_label, flags in (("non-PIE", []), ("PIE", ["-Wl,-pie"])):
        exe = os.path.join(cwd, f"test_custom_init_{mode_label}")
        p = run_cmd([lfortran, "--no-color", "-v", *flags, "-Wl,--init=setup",
                     obj, "-o", exe], cwd, env={})
        if p.returncode:
            failures.append(f"custom DT_INIT ({mode_label}) link failed:\n{p.stdout}")
            continue
        # Older glibc startup objects call _init directly, not DT_INIT.
        # check_legacy_initfini exercises that system startup path.
        if "/lfortran_crt1.o " not in p.stdout:
            continue
        r = run_cmd([exe, "x"], cwd, env={})
        if r.returncode:
            failures.append(f"custom DT_INIT ({mode_label}) failed (rc={r.returncode}):\n{r.stdout}")
    return failures


def check_data_start(lfortran, cwd, env):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc:
        return []
    obj, p = compile_c(cc, cwd, env, "test_data_start", C_DATA_START_TEST)
    if p.returncode:
        return [f"glibc data-start C compile failed:\n{p.stdout}"]
    exe = os.path.join(cwd, "test_data_start")
    p = run_cmd([lfortran, "--no-color", obj, "-o", exe], cwd, env={})
    if p.returncode:
        return [f"glibc data-start link failed:\n{p.stdout}"]
    readelf = shutil.which("llvm-readelf")
    if readelf:
        symbols = run_cmd([readelf, "-s", exe], cwd, env=env)
        # glibc's assembly label can be NOTYPE; only the binding matters.
        if symbols.returncode or not re.search(r"\bWEAK\s+\S+\s+\S+\s+data_start\b", symbols.stdout):
            return [f"glibc data_start must be weak:\n{symbols.stdout}"]
    r = run_cmd([exe], cwd, env={})
    return [] if r.returncode == 0 else [f"glibc data-start check failed ({r.returncode}):\n{r.stdout}"]


def check_host_loader_symbols(lfortran, cwd, env):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc:
        return []
    tls_obj, p = compile_c(cc, cwd, env, "test_loader_tls", C_LOADER_TLS_TEST)
    debug_obj, q = compile_c(cc, cwd, env, "test_loader_debug", C_LOADER_DEBUG_TEST)
    if p.returncode or q.returncode:
        return [f"loader symbol test C compile failed:\n{p.stdout}{q.stdout}"]

    failures = []
    p = run_cmd([lfortran, "--no-color", "--shared", tls_obj, "-Wl,-z,defs",
                 "-o", "test_loader_tls.so"], cwd, env={})
    if p.returncode:
        failures.append(f"shared library using dynamic TLS failed to link:\n{p.stdout}")
    for label, flags in (("non-PIE", []), ("PIE", ["-Wl,-pie"])):
        exe = os.path.join(cwd, "test_loader_debug_" + label)
        p = run_cmd([lfortran, "--no-color", *flags, debug_obj, "-o", exe], cwd, env={})
        if p.returncode:
            failures.append(f"executable using _r_debug ({label}) failed to link:\n{p.stdout}")
            continue
        r = run_cmd([exe], cwd, env={})
        if r.returncode:
            failures.append(f"executable using _r_debug ({label}) failed (rc={r.returncode}):\n{r.stdout}")
    return failures


def check_nonshared_wrappers(lfortran, cwd, env):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc:
        return []
    dso_obj, p = compile_c(cc, cwd, env, "test_nonshared_dso", C_NONSHARED_OVERRIDE_DSO)
    driver_obj, q = compile_c(cc, cwd, env, "test_nonshared_driver", C_NONSHARED_OVERRIDE_DRIVER)
    if p.returncode or q.returncode:
        return [f"glibc wrapper overrides C compile failed:\n{p.stdout}{q.stdout}"]

    # Force fallback archive extraction even when host libc defines these symbols.
    archive = bundle_dir(lfortran).parent / "liblfortran_nonshared.a"
    dso = os.path.join(cwd, "libtest_nonshared.so")
    driver = os.path.join(cwd, "test_nonshared_driver")
    p = run_cmd([lfortran, "--no-color", "--shared", dso_obj, str(archive),
                 "-Wl,-z,defs", "-o", dso], cwd, env={})
    q = run_cmd([lfortran, "--no-color", driver_obj, "-ldl", "-o", driver], cwd, env={})
    if p.returncode or q.returncode:
        return [f"glibc wrapper overrides link failed:\n{p.stdout}{q.stdout}"]
    r = run_cmd([driver, dso], cwd, env={})
    if r.returncode:
        return [f"glibc wrapper overrides failed (rc={r.returncode}):\n{r.stdout}"]
    return []


def check_host_library_search(lfortran, cwd, env, cc, obj):
    failures = []
    # The custom library supplies a symbol absent from the real librt. Test
    # forwarded search paths even on systems with development libraries.
    custom = Path(cwd) / "override"
    custom.mkdir()
    impl, p = compile_c(cc, cwd, env, "custom_rt", "int lf_custom_rt(void) { return 0; }")
    caller, q = compile_c(cc, cwd, env, "call_rt",
                          "extern int lf_custom_rt(void); int main(void) { return lf_custom_rt(); }")
    if p.returncode or q.returncode:
        return [f"custom librt compile failed:\n{p.stdout}{q.stdout}"]
    (custom / "librt.so").write_text(f'INPUT("{impl}")\n')
    for flags in ([f"-L{custom}", "-lrt"], [f"-Wl,-L{custom},-lrt"], [f"-Wl,-L,{custom},-lrt"]):
        p = run_cmd([lfortran, caller, *flags, "-o", "custom_rt"], cwd, env={})
        if p.returncode:
            failures.append(f"custom librt hidden with {flags}:\n{p.stdout}")

    # Force the packaged linker scripts ahead of any system development
    # files. Linking an existing object needs no writable temporary directory.
    scripts = bundle_dir(lfortran) / "host-libs"
    depfile = Path(cwd) / "runtime.d"
    cmd = [lfortran, obj, f"-L{scripts}", *["-l" + name for name in GLIBC_LIBS],
           "-o", "runtime_deps"]
    no_tmp = {"TMPDIR": str(Path(cwd) / "nonexistent")}
    p = run_cmd(cmd + [f"-Wl,--dependency-file={depfile}"], cwd, env=no_tmp)
    if p.returncode and "unknown argument '--dependency-file=" in p.stdout:
        # Older LLD versions (including 11) lack --dependency-file.
        p = run_cmd(cmd, cwd, env=no_tmp)
    elif not p.returncode:
        deps = depfile.read_text()
        for name, soname in GLIBC_LIBS.items():
            script = scripts / f"lib{name}.so"
            if not script.is_file() or str(script) not in deps or "/" + soname not in deps:
                failures.append(f"expected persistent dependencies on {script} and {soname}:\n{deps}")
    if p.returncode:
        failures.append(f"host library link without TMPDIR failed:\n{p.stdout}")
    return failures


def check_glibc_libraries(lfortran, cwd, env):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc:
        return []
    obj, p = compile_c(cc, cwd, env, "test_glibc_libs", C_GLIBC_LIBS_TEST, ["-D_GNU_SOURCE"])
    if p.returncode:
        return [f"glibc libraries C compile failed:\n{p.stdout}"]
    exe = os.path.join(cwd, "test_glibc_libs")
    flags = ["-l" + name for name in GLIBC_LIBS]
    p = run_cmd([lfortran, "--no-color", "-v", obj, *flags, "-o", exe], cwd, env={})
    if p.returncode:
        return [f"glibc libraries link failed:\n{p.stdout}"]
    failures = []
    r = run_cmd([exe], cwd, env={})
    if r.returncode:
        failures.append(f"glibc libraries run failed ({r.returncode}):\n{r.stdout}")

    failures += check_host_library_search(lfortran, cwd, env, cc, obj)

    # LLD itself resolves forwarded -l switches and the ones in linker scripts.
    script_dir = os.path.join(cwd, "glibc_libs_script")
    os.makedirs(script_dir)
    with open(os.path.join(script_dir, "liblf_glibc_libs.so"), "w") as f:
        f.write("INPUT(" + " ".join(flags) + ")\n")
    for label, extra in (
        ("forwarded", ["-Wl," + ",".join(flags)]),
        ("forwarded group", ["-Wl,--start-group," + ",".join(flags) + ",--end-group"]),
        ("linker script", [f"-L{script_dir}", "-llf_glibc_libs"]),
    ):
        exe = os.path.join(cwd, "test_glibc_libs_" + label.replace(" ", "_"))
        p = run_cmd([lfortran, "--no-color", "-v", obj, *extra, "-o", exe], cwd, env={})
        if p.returncode:
            failures.append(f"glibc libraries ({label}) link failed:\n{p.stdout}")
            continue
        r = run_cmd([exe], cwd, env={})
        if r.returncode:
            failures.append(f"glibc libraries ({label}) run failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_compiler_rt_unwind(lfortran, cwd, env, sysroot):
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if not cc:
        return []
    obj, p = compile_c(cc, cwd, env, "test_unwind", C_UNWIND_TEST,
                       ["-funwind-tables", "-fno-omit-frame-pointer"])
    if p.returncode:
        return [f"unwind C compile failed:\n{p.stdout}"]
    failures = []
    cases = [("dynamic", []), ("static", ["--static"])]
    unwinder = Path(env["CONDA_PREFIX"]) / "lib/libgcc_s.so.1"
    if unwinder.is_file():
        vendor = Path(cwd) / "vendor_unwind"
        vendor.mkdir()
        (vendor / "libgcc_s.so").symlink_to(unwinder)
        cases.append(("vendor", [f"--sysroot={sysroot}", f"-Wl,-L,{vendor}"]))
    for label, flags in cases:
        exe = os.path.join(cwd, f"test_unwind_{label}")
        p = run_cmd([lfortran, "--no-color", "-v", "--linker-crt=compiler-rt", *flags, obj, "-o", exe],
                    cwd, env=env)
        if p.returncode:
            failures.append(f"{label} compiler-rt unwind link failed:\n{p.stdout}")
            continue
        if label == "vendor" and " -lgcc_s " not in p.stdout:
            failures.append(f"compiler-rt ignored user unwind directory:\n{p.stdout}")
        # LLD 10-15 misrelocate the frame registration in compiler-rt's
        # crtbegin; those builds stage a replacement for every link.
        replacement = bundle_dir(lfortran).parent / "lfortran_crtbegin.o"
        if replacement.exists() and ("/lfortran_crtbegin.o " not in p.stdout
                                     or "clang_rt.crtbegin" in p.stdout):
            failures.append(f"{label} compiler-rt unwind: expected {replacement}:\n{p.stdout}")
        r = run_cmd([exe], cwd, env=env)
        if r.returncode:
            failures.append(f"{label} compiler-rt unwind run failed ({r.returncode}):\n{r.stdout}")
    return failures


def make_self_contained_sysroot(cwd, sysroot, gcc_lib):
    """A sysroot with its own GCC in usr/lib/gcc, as a full Linux tree has."""
    root = Path(cwd) / "self_contained" / "sysroot"
    usr_lib = root / "usr" / "lib"
    usr_lib.mkdir(parents=True)
    source = Path(sysroot)
    for entry in source.iterdir():
        if entry.name != "usr":
            (root / entry.name).symlink_to(entry)
    for entry in (source / "usr").iterdir():
        if entry.name != "lib":
            (root / "usr" / entry.name).symlink_to(entry)
    if (source / "usr" / "lib").is_dir():
        for entry in (source / "usr" / "lib").iterdir():
            if entry.name != "gcc":
                (usr_lib / entry.name).symlink_to(entry)
    gcc = usr_lib / "gcc" / gcc_lib.parent.name / gcc_lib.name
    gcc.parent.mkdir(parents=True)
    gcc.symlink_to(gcc_lib)
    return root, gcc


def check_forwarded_sysroot(lfortran, cwd, src, root):
    addon = root / "addon"
    addon.mkdir()
    (addon / "liblf_forwarded.a").write_bytes(b"!<arch>\n")
    alternate = root.parent / "alternate" / "sysroot"
    alternate.parent.mkdir()
    alternate.symlink_to(root, target_is_directory=True)

    failures = []
    cases = [
        ("joined_L", [f"-Wl,-L{root}"], ""),
        ("split_L", [f"-Wl,--start-group,-L,{addon},-llf_forwarded,--end-group"],
         f"--start-group -L{addon} -llf_forwarded --end-group"),
        ("separate_L", ["-Wl,-L", f"-Wl,{root}"], ""),
        ("joined_sysroot", [f"-Wl,--sysroot={root}"], ""),
        ("split_sysroot", [f"-Wl,--sysroot,{root},-rpath,--sysroot=/lf_linker_rpath"],
         "-rpath --sysroot=/lf_linker_rpath"),
        ("direct_L_first", [f"-Wl,-L{alternate}", f"-L{root}"], ""),
        ("linker_arg_L", ["--linker-arg=-L", f"--linker-arg={root}"], ""),
        ("linker_arg_direct_L_first", [f"--linker-arg=-L{alternate}", f"-L{root}"], ""),
        ("same_sysroot", [f"--sysroot={root}", f"-Wl,--sysroot={alternate}"], ""),
    ]
    for label, flags, expected in cases:
        exe = os.path.join(cwd, "forwarded_" + label)
        p = run_cmd([lfortran, "--no-color", "-v", *flags, src, "-o", exe], cwd, env={})
        link_line = next((line for line in p.stdout.splitlines() if line.startswith("ld.lld ")), "")
        startup = re.escape(str(root)) + r"/[^ ]*/crt1\.o "
        if (p.returncode or link_line.count(f"--sysroot={root} ") != 1
                or not re.search(startup, link_line) or expected not in link_line):
            failures.append(f"{label}: expected startup files under sysroot {root}:\n{p.stdout}")
    for path in ("sysroot", "sysroot/usr/lib", "./sysroot/usr/lib"):
        for flag in (f"-L{path}", f"-Wl,-L,{path}"):
            p = run_cmd([lfortran, "-v", flag, src, "-o", "relative_root"], root.parent, env={})
            if p.returncode or not re.search(r"--sysroot=(?:\./)?sysroot ", p.stdout) or "/crt1.o " not in p.stdout:
                failures.append(f"{flag}: did not select the relative sysroot:\n{p.stdout}")
    for switches, pie in (("--no-pie,-pie", True), ("--pie,-no-pie", False),
                          ("-no-pie,--pie", True), ("-pie,--no-pie", False),
                          ("--pic-executable,-no-pie", False),
                          ("-no-pie,--pic-executable", True)):
        exe = root.parent / "mixed_pie"
        p = run_cmd([lfortran, "-v", f"--sysroot={root}", f"-Wl,{switches}",
                     src, "-o", exe], cwd, env={})
        startup = "Scrt1.o" if pie else "crt1.o"
        if p.returncode or f"/{startup} " not in p.stdout:
            failures.append(f"{switches}: expected {startup}:\n{p.stdout}")
            continue
        # e_type in the little-endian ELF header: ET_DYN (3) vs ET_EXEC (2).
        with exe.open("rb") as f:
            f.seek(16)
            if int.from_bytes(f.read(2), "little") != (3 if pie else 2):
                failures.append(f"{switches}: output type disagrees with {startup}")
    return failures


def check_static_search_paths(lfortran, cwd, src, sysroot, gcc_lib):
    # Keep the C runtime in the sysroot but supply the unwinder separately.
    root = Path(cwd) / "static_search" / "sysroot"
    lib = root / "unwinder"
    lib.mkdir(parents=True)
    for entry in Path(sysroot).iterdir():
        (root / entry.name).symlink_to(entry)
    archive = lib / "libgcc_eh.a"
    archive.symlink_to(gcc_lib / archive.name)
    failures = []
    for flags in ([f"-L{lib}"], [f"-Wl,-L,{lib}"], ["-L=/unwinder"], [archive]):
        exe = root / "hello"
        p = run_cmd([lfortran, "--static", "--linker-crt=compiler-rt",
                     f"--sysroot={root}", src, *flags, "-o", exe], cwd, env={})
        if p.returncode:
            failures.append(f"static link with {flags} failed:\n{p.stdout}")
            continue
        r = run_cmd([exe], cwd, env={})
        if r.returncode or "hello from lld" not in r.stdout:
            failures.append(f"static executable with {flags} failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_self_contained_sysroot(lfortran, cwd, src, sysroot, real_prefix):
    target = os.uname().machine.replace("ppc64le", "powerpc64le")
    gcc_libs = sorted(Path(real_prefix, "lib", "gcc").glob(f"{target}-*/*/crtbegin.o"))
    if not gcc_libs:
        return []
    root, gcc = make_self_contained_sysroot(cwd, sysroot, gcc_libs[-1].parent)
    failures = check_forwarded_sysroot(lfortran, cwd, src, root)
    user_lib = root.parent / "user_lib"
    user_lib.mkdir()
    (user_lib / "liblfortran_runtime.so").write_text("invalid shared library\n")
    (user_lib / "liblfortran_runtime_static.a").write_text("invalid static library\n")
    cases = [
        ("default", [f"-L{user_lib}"], True),
        ("--linker-crt=gcc", ["--linker-crt=gcc"], True),
        ("--static", ["--static", f"-L{user_lib}"], True),
    ]
    if (bundle_dir(lfortran) / "libclang_rt.builtins.a").exists():
        cases.append(("--static compiler-rt", ["--static", "--linker-crt=compiler-rt"], True))
        if (gcc / "libgcc_eh.a").is_file():
            failures += check_static_search_paths(lfortran, cwd, src, sysroot, gcc)
    cxx = shutil.which("c++") or shutil.which("g++") or shutil.which("clang++")
    inputs = {"fortran": src}
    if cxx:
        cpp = os.path.join(cwd, "self_contained_eh.cpp")
        with open(cpp, "w") as f:
            f.write(CPP_EH_TEST)
        obj = os.path.join(cwd, "self_contained_eh.o")
        if run_cmd([cxx, "-fPIC", "-c", cpp, "-o", obj], cwd, env=base_env()).returncode == 0:
            inputs["c++"] = obj
            # libstdc++ comes from the sysroot's GCC. Only link: the host
            # libstdc++.so.6 can be older than that GCC's.
            cases.append(("default -lstdc++", ["-lstdc++"], False))
            if (bundle_dir(lfortran) / "libclang_rt.builtins.a").exists():
                cases.append(("compiler-rt -lstdc++",
                              ["--linker-crt=compiler-rt", "-lstdc++"], False))
    for label, flags, run in cases:
        source = inputs["c++"] if "-lstdc++" in flags else inputs["fortran"]
        exe = os.path.join(cwd, "self_contained_" + label.replace(" ", "_").replace("-", ""))
        p = run_cmd([lfortran, "--no-color", "-v", f"--sysroot={root}", *flags, source, "-o", exe],
                    cwd, env={})
        if p.returncode or f"-L{gcc} " not in p.stdout:
            failures.append(f"self-contained sysroot ({label}): expected GCC from {gcc}:\n{p.stdout}")
            continue
        if "/crt/host-libs" in p.stdout:
            failures.append(f"{label}: unexpected host fallback with --sysroot:\n{p.stdout}")
        if run:
            r = run_cmd([exe, "sysroot_ok"], cwd, env={})
            if r.returncode or "hello from lld" not in r.stdout:
                failures.append(f"self-contained sysroot ({label}) run failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_foreign_runtime(lfortran, cwd, src, real_prefix, sysroot):
    # Another LFortran's runtime, such as a distribution package in
    # /usr/lib/<triple>, can sit in a directory the linker searches
    # automatically. It must not replace the compiler's own runtime.
    prefix = Path(cwd) / "foreign_runtime"
    lib = prefix / "lib"
    lib.mkdir(parents=True)
    cases = [("default", [])]
    if real_prefix and sysroot:
        # Mirror the toolchain prefix so that a static link finds its libc.
        for entry in Path(real_prefix).iterdir():
            if entry.name != "lib":
                (prefix / entry.name).symlink_to(entry)
        for entry in Path(real_prefix, "lib").iterdir():
            if not entry.name.startswith("liblfortran_runtime"):
                (lib / entry.name).symlink_to(entry)
        cases.append(("--static", ["--static"]))
    (lib / "liblfortran_runtime.so").write_text("foreign shared runtime\n")
    (lib / "liblfortran_runtime_static.a").write_text("foreign static runtime\n")
    env = dict(base_env(), CONDA_PREFIX=str(prefix))
    failures = []
    for label, flags in cases:
        exe = os.path.join(cwd, "foreign_runtime_" + label.replace("-", ""))
        p = run_cmd([lfortran, "--no-color", "-v", *flags, src, "-o", exe], cwd, env=env)
        if p.returncode:
            failures.append(f"foreign runtime ({label}): link failed:\n{p.stdout}")
            continue
        r = run_cmd([exe, "runtime_ok"], cwd, env=env)
        if r.returncode or "hello from lld" not in r.stdout:
            failures.append(f"foreign runtime ({label}): run failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_driver_operands(lfortran, cwd, src, env):
    """Each `--code-model` is validated, and a file after `--` stays a file."""
    failures = []
    invalid = {"x86_64": "tiny", "aarch64": "kernel"}.get(os.uname().machine)
    if invalid is not None:
        for flags in ([f"--code-model={invalid}", "--code-model=small"],
                      ["--code-model", invalid, "--code-model", "small"]):
            p = run_cmd([lfortran, "--no-color", "-c", *flags, src, "-o",
                         os.path.join(cwd, "bad_code_model.o")], cwd, env=env)
            if p.returncode == 0 or f"unsupported code model '{invalid}'" not in p.stdout:
                failures.append(f"expected unsupported code model for {flags}:\n{p.stdout}")

    obj = "-fPIC.o"
    p = run_cmd([lfortran, "--no-color", "-c", src, "-o", obj], cwd, env=env)
    if p.returncode != 0:
        return failures + [f"compiling {obj} failed:\n{p.stdout}"]
    for linker in ([], ["--linker=gcc"]):
        exe = os.path.join(cwd, "dash_object")
        p = run_cmd([lfortran, "--no-color", *linker, "-o", exe, "--", obj],
                    cwd, env=env)
        if p.returncode != 0:
            failures.append(f"linking {obj} after -- with {linker} failed:\n{p.stdout}")
            continue
        p = run_cmd([exe], cwd, env=env)
        if p.returncode != 0 or "hello from lld" not in p.stdout:
            failures.append(f"{obj} linked with {linker} did not run:\n{p.stdout}")
    return failures


def check_split_linker_operands(lfortran, cwd, src, env):
    """A forwarded linker option takes the next linker argument, even one
    that starts with `-`, and never an object file."""
    failures = []
    side_src = os.path.join(cwd, "operand_side.f90")
    with open(side_src, "w") as f:
        f.write("subroutine operand_probe() bind(c, name='operand_probe')\n"
                "end subroutine\n")
    side = os.path.join(cwd, "operand_side.o")
    main_obj = os.path.join(cwd, "operand_main.o")
    for source, obj in ((side_src, side), (src, main_obj)):
        p = run_cmd([lfortran, "--no-color", "-c", source, "-o", obj], cwd, env=env)
        if p.returncode != 0:
            return [f"compiling {obj} failed:\n{p.stdout}"]
    nm = shutil.which("llvm-nm", path=env.get("PATH")) or shutil.which("nm", path=env.get("PATH"))
    exe = os.path.join(cwd, "operand_exe")
    for linker in ([], ["--linker=gcc"]):
        for option, operand in (("--trace-symbol", "-pie"), ("-y", "-pie"),
                                ("--exclude-libs", "ALL"), ("--init", "-pie"),
                                ("-init", "operand_probe")):
            for forwarded in ([f"--linker-arg={option}", f"--linker-arg={operand}"],
                              [f"-Wl,{option},{operand}"]):
                label = f"{linker} {forwarded}"
                if os.path.exists(exe):
                    os.remove(exe)
                p = run_cmd([lfortran, "--no-color", *linker, *forwarded,
                             side, main_obj, "-o", exe], cwd, env=env)
                if p.returncode != 0:
                    failures.append(f"{label}: link failed:\n{p.stdout}")
                    continue
                if nm is not None:
                    symbols = run_cmd([nm, exe], cwd, env=env)
                    if "operand_probe" not in symbols.stdout:
                        failures.append(f"{label}: {side} was not linked")
                # The operand -pie does not select a PIE link
                if not linker:
                    with open(exe, "rb") as f:
                        f.seek(16)
                        if int.from_bytes(f.read(2), "little") != 2:
                            failures.append(f"{label}: not a non-PIE executable")
            for forwarded in ([f"--linker-arg={option}"], [f"-Wl,{option}"]):
                p = run_cmd([lfortran, "--no-color", *linker, *forwarded,
                             side, main_obj, "-o", exe], cwd, env=env)
                expected = f"missing operand of linker option '{option}'"
                if p.returncode == 0 or expected not in p.stdout:
                    failures.append(f"{linker} {forwarded}: expected {expected}:\n{p.stdout}")
    return failures


def check_gpsize_linker_option(lfortran, cwd, env):
    """GNU ld takes the next linker argument as the size of `-G` only if it
    is a number; otherwise `-G` links a shared object and the next argument
    is linked. LLD always takes the next argument, so the built-in linker
    requires a size."""
    failures = []
    side_src = os.path.join(cwd, "gpsize_side.f90")
    with open(side_src, "w") as f:
        f.write("subroutine gpsize_probe() bind(c, name='gpsize_probe')\n"
                "end subroutine\n")
    side = os.path.join(cwd, "gpsize_side.o")
    p = run_cmd([lfortran, "--no-color", "--pic", "-c", side_src, "-o", side],
                cwd, env=env)
    if p.returncode != 0:
        return [f"compiling {side} failed:\n{p.stdout}"]
    nm = shutil.which("llvm-nm", path=env.get("PATH")) or shutil.which("nm", path=env.get("PATH"))
    lib = os.path.join(cwd, "gpsize_lib.so")

    def link(linker, before, after, obj=side):
        if os.path.exists(lib):
            os.remove(lib)
        return run_cmd([lfortran, "--no-color", "--shared", *linker, *before,
                        obj, *after, "-o", lib], cwd, env=env)

    def check_linked(label, p):
        if p.returncode != 0:
            failures.append(f"{label}: link failed:\n{p.stdout}")
        elif nm is not None and "gpsize_probe" not in run_cmd([nm, lib], cwd, env=env).stdout:
            failures.append(f"{label}: {side} was not linked")

    gcc = ["--linker=gcc"]
    for forwarded in (["-Wl,-G"], ["--linker-arg=-G"], ["-Wl,-G,-rpath,/opt/x"],
                      ["-Wl,-G,8"]):
        check_linked(f"gcc {forwarded} before", link(gcc, forwarded, []))
        check_linked(f"gcc {forwarded} after", link(gcc, [], forwarded))
    # A relative file name that starts with a digit is still a file
    for name in ("21043", "21043_side.o"):
        shutil.copyfile(side, os.path.join(cwd, name))
        for forwarded in (["-Wl,-G"], ["--linker-arg=-G"]):
            check_linked(f"gcc {forwarded} {name}",
                         link(gcc, forwarded, [], obj=name))
    for forwarded in (["-Wl,-G,-rpath"], ["-Wl,-G", "-Wl,-rpath"],
                      ["--linker-arg=-G", "--linker-arg=-rpath"]):
        p = link(gcc, forwarded, [])
        expected = "missing operand of linker option '-rpath'"
        if p.returncode == 0 or expected not in p.stdout:
            failures.append(f"gcc {forwarded}: expected {expected}:\n{p.stdout}")
    for forwarded in (["-Wl,-G"], ["--linker-arg=-G"], ["-Wl,-G,-rpath,/opt/x"]):
        p = link([], forwarded, [])
        expected = "requires a size after forwarded linker option '-G'"
        if p.returncode == 0 or expected not in p.stdout:
            failures.append(f"lld {forwarded}: expected {expected}:\n{p.stdout}")
    for forwarded in (["-Wl,-G,0"], ["--linker-arg=-G", "--linker-arg=8"]):
        check_linked(f"lld {forwarded}", link([], forwarded, []))
    return failures


def check_backend_relocation_model(lfortran, cwd, env):
    """The C and Fortran backends compile their generated source with the
    selected relocation model, so that --pic objects link into a shared
    library."""
    failures = []
    src = os.path.join(cwd, "backend_pic.f90")
    with open(src, "w") as f:
        f.write("module backend_pic_mod\n"
                "    implicit none\n"
                "    integer :: counter = 0\n"
                "contains\n"
                "    subroutine increment()\n"
                "        counter = counter + 1\n"
                "        if (counter /= 1) error stop 'wrong counter'\n"
                "    end subroutine increment\n"
                "end module backend_pic_mod\n"
                "\n"
                "program backend_pic\n"
                "    use backend_pic_mod, only: increment\n"
                "    implicit none\n"
                "    call increment()\n"
                "end program backend_pic\n")
    path = env.get("PATH")
    for backend, compiler in (("c", "gcc"), ("fortran", "gfortran")):
        if shutil.which(compiler, path=path) is None:
            continue
        obj = os.path.join(cwd, f"backend_pic_{backend}.o")
        p = run_cmd([lfortran, "--no-color", f"--backend={backend}", "--pic",
                     "-c", src, "-o", obj], cwd, env=env)
        if p.returncode != 0:
            failures.append(f"--backend={backend} --pic -c failed:\n{p.stdout}")
            continue
        lib = os.path.join(cwd, f"libbackend_pic_{backend}.so")
        p = run_cmd([lfortran, "--no-color", "--shared", obj, "-o", lib],
                    cwd, env=env)
        if p.returncode != 0:
            failures.append(f"--backend={backend} --pic object did not link "
                            f"into a shared library:\n{p.stdout}")
    p = run_cmd([lfortran, "--no-color", "-v", "--backend=c", "--pie", "-c",
                 src, "-o", os.path.join(cwd, "backend_pie_c.o")], cwd, env=env)
    if p.returncode != 0 or " -fPIE " not in p.stdout:
        failures.append(f"--backend=c --pie did not compile with -fPIE:\n{p.stdout}")
    return failures


def check_diagnostics(lfortran, cwd, src):
    failures = []
    # Invalid --linker-crt value
    p = run_cmd(
        [lfortran, "--no-color", "--linker-crt=invalid_mode", src, "-o", os.path.join(cwd, "bad1")],
        cwd, env={},
    )
    if p.returncode == 0 or "unknown --linker-crt value" not in p.stdout:
        failures.append(f"expected error for --linker-crt=invalid_mode:\n{p.stdout}")

    # Nonexistent --sysroot
    p = run_cmd(
        [lfortran, "--no-color", "--sysroot=/nonexistent_lfortran_sysroot_xyz", src, "-o", os.path.join(cwd, "bad2")],
        cwd, env={},
    )
    if p.returncode == 0 or "sysroot directory does not exist" not in p.stdout:
        failures.append(f"expected error for nonexistent --sysroot:\n{p.stdout}")

    # Incomplete --sysroot (empty directory)
    empty_root = os.path.join(cwd, "empty_sysroot")
    os.makedirs(empty_root, exist_ok=True)
    p = run_cmd(
        [lfortran, "--no-color", f"--sysroot={empty_root}", src, "-o", os.path.join(cwd, "bad3")],
        cwd, env={},
    )
    if p.returncode == 0 or "could not find C startup files" not in p.stdout:
        failures.append(f"expected error for incomplete --sysroot:\n{p.stdout}")

    for flags, expected in (
        ([f"--sysroot={empty_root}", "-Wl,--sysroot=/"], "conflicting sysroot directories"),
        ([f"-Wl,--sysroot,{empty_root},--sysroot=/"], "conflicting sysroot directories"),
        (["-Wl,--sysroot=/nonexistent_lfortran_sysroot_xyz"], "sysroot directory does not exist"),
        (["-Wl,--sysroot="], "missing path for forwarded linker option"),
        (["-Wl,-L"], "missing operand of linker option '-L'"),
        # The operand of a forwarded option is never a file or library input
        (["--linker-arg=-L"], "missing operand of linker option '-L'"),
        (["--linker-arg=-rpath"], "missing operand of linker option '-rpath'"),
        (["--linker=gcc", "--linker-arg=-L"], "missing operand of linker option '-L'"),
    ):
        p = run_cmd([lfortran, "--no-color", *flags, src, "-o", os.path.join(cwd, "bad_forwarded")],
                    cwd, env={})
        if p.returncode == 0 or expected not in p.stdout:
            failures.append(f"expected {expected} for {flags}:\n{p.stdout}")

    # An explicitly selected CRT (including the default CRT) and sysroot
    # must never be silently ignored by another driver.
    for driver in ("--backend=c", "--backend=cpp", "--backend=fortran", "--linker=gcc"):
        for option in ("--linker-crt=lfortran", "--linker-crt=compiler-rt", "--sysroot=/"):
            p = run_cmd([lfortran, "--no-color", driver, option, src, "-o", "bad_driver"],
                        cwd, env={})
            if p.returncode == 0 or "only supported with the built-in Linux ELF LLD linker" not in p.stdout:
                failures.append(f"expected error for {driver} {option}:\n{p.stdout}")
    return failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    args = parser.parse_args()

    lfortran = os.path.abspath(args.lfortran)
    workdir = os.path.abspath(args.workdir)
    os.makedirs(workdir, exist_ok=True)

    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "hello_lld.f90")
        with open(src, "w") as f:
            f.write(FORTRAN_SRC)

        # Case 1: Default self-sufficient linking in an empty environment
        # (non-PIE, PIE, and explicit -lm -lc).
        failures += check_self_sufficient(
            lfortran, cwd, src, "hello_self_sufficient", [],
            "default self-sufficient (non-PIE)",
        )
        failures += check_self_sufficient(
            lfortran, cwd, src, "hello_self_sufficient_pie", ["-Wl,-pie"],
            "default self-sufficient (PIE)",
        )
        failures += check_self_sufficient(
            lfortran, cwd, src, "hello_self_sufficient_lm_lc", ["-lm", "-lc"],
            "default self-sufficient (explicit -lm -lc)",
        )
        failures += check_host_without_access(lfortran, cwd, src, base_env())
        failures += check_gcc_s_script(lfortran, cwd, src)

        failures += check_compiler_rt_layouts(lfortran, cwd, src)
        failures += check_bundled_library_search(lfortran, cwd, src)

        # Case 2: C/C++ interop, builtins accuracy, constructors, and shared DSO dlclose.
        failures += check_c_and_cpp_interop(lfortran, cwd, base_env())
        real_prefix = find_gcc_prefix()
        sysroot = find_sysroot(real_prefix)
        failures += check_implicit_libraries(lfortran, cwd, base_env(), sysroot)
        failures += check_legacy_initfini(lfortran, cwd, base_env())
        failures += check_custom_init(lfortran, cwd, base_env())
        failures += check_data_start(lfortran, cwd, base_env())
        failures += check_host_loader_symbols(lfortran, cwd, base_env())
        failures += check_nonshared_wrappers(lfortran, cwd, base_env())
        failures += check_glibc_libraries(lfortran, cwd, base_env())
        failures += check_foreign_runtime(lfortran, cwd, src, real_prefix, sysroot)

        # Case 3: Diagnostics for invalid/unsupported options and malformed sysroots.
        failures += check_diagnostics(lfortran, cwd, src)
        failures += check_driver_operands(lfortran, cwd, src, base_env())
        failures += check_split_linker_operands(lfortran, cwd, src, base_env())
        failures += check_gpsize_linker_option(lfortran, cwd, base_env())
        failures += check_backend_relocation_model(lfortran, cwd, base_env())

        # Case 4: Opt-in --linker-crt=gcc, --sysroot, and --static.
        if real_prefix is not None:
            fake_prefix = make_fake_prefix(cwd, real_prefix)
            fake_bin = os.path.join(fake_prefix, "bin")
            empty_conda = os.path.join(cwd, "empty_conda")
            os.makedirs(empty_conda)

            env1 = base_env()
            env1["CONDA_PREFIX"] = empty_conda
            env1["PATH"] = fake_bin + os.pathsep + env1.get("PATH", "")
            failures += check_path_prefix(lfortran, cwd, fake_prefix, env1)
            failures += check_gcc_crt_mode(
                lfortran, cwd, src, "hello_trampoline", env1, fake_prefix,
                "--linker-crt=gcc clobbered CONDA_PREFIX",
            )
            bundle = bundle_dir(lfortran)
            if (bundle / "libclang_rt.builtins.a").is_file():
                for missing in ("lfortran_crt1.o", "lfortran_crtbegin.o", "liblfortran_runtime_div.a"):
                    if not (bundle.parent / missing).is_file():
                        continue
                    runtime = Path(cwd) / f"without_{missing}"
                    runtime.mkdir()
                    for entry in bundle.parent.iterdir():
                        if entry.name != missing:
                            (runtime / entry.name).symlink_to(entry)
                    failures += check_gcc_crt_mode(
                        lfortran, cwd, src, f"fallback_{missing}",
                        dict(env1, LFORTRAN_RUNTIME_LIBRARY_DIR=str(runtime)), fake_prefix,
                        f"default GCC fallback without {missing}", explicit=False,
                    )

            env2 = base_env()
            env2["CONDA_PREFIX"] = ""
            env2["PATH"] = fake_bin + "//" + os.pathsep + os.pathsep + env2.get("PATH", "")
            failures += check_gcc_crt_mode(
                lfortran, cwd, src, "hello_trailing_slash", env2, fake_prefix,
                "--linker-crt=gcc empty CONDA_PREFIX + trailing slash PATH",
            )

            failures += check_split_stack(lfortran, cwd, base_env(), sysroot)
            if sysroot:
                env_cur = base_env()
                env_cur["CONDA_PREFIX"] = real_prefix
                cases = [
                    ("explicit --sysroot", [f"--sysroot={sysroot}"]),
                    ("static default", ["--static"]),
                    ("static inferred sysroot", ["--static", f"-L{sysroot}/usr/lib64"]),
                    ("static explicit --sysroot", ["--static", f"--sysroot={sysroot}"]),
                    ("static --linker-crt=gcc", ["--static", "--linker-crt=gcc"]),
                ]
                if (bundle_dir(lfortran) / "libclang_rt.builtins.a").exists():
                    cases.extend([
                        ("compiler-rt installed sysroot", ["--linker-crt=compiler-rt"]),
                        ("explicit compiler-rt", ["--linker-crt=compiler-rt",
                                                 f"--sysroot={sysroot}", "-lstdc++"]),
                        ("static compiler-rt", ["--static", "--linker-crt=compiler-rt"]),
                    ])
                    failures += check_compiler_rt_unwind(lfortran, cwd, env_cur, sysroot)
                failures += check_self_contained_sysroot(lfortran, cwd, src, sysroot, real_prefix)
                for label, extra in cases:
                    exe = os.path.join(cwd, "hello_" + label.replace(" ", "_").replace("-", ""))
                    p = run_cmd([lfortran, "--no-color", "-v"] + extra + [src, "-o", exe], cwd, env=env_cur)
                    if p.returncode != 0:
                        failures.append(f"{label}: compile failed ({p.returncode}):\n{p.stdout}")
                    else:
                        if label == "compiler-rt installed sysroot" and f"--sysroot={sysroot} " not in p.stdout:
                            failures.append(f"{label}: expected installed sysroot {sysroot}:\n{p.stdout}")
                        r = run_cmd([exe, "sysroot_ok", "two", "three"], cwd, env=env_cur)
                        if r.returncode != 0 or "hello from lld" not in r.stdout:
                            failures.append(f"{label}: run failed ({r.returncode}):\n{r.stdout}")

    if failures:
        for msg in failures:
            print("FAIL:", msg, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
