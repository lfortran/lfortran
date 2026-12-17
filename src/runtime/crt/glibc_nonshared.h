#pragma once

/* Before glibc 2.33 these stat and mknod entry points were supplied by
 * libc_nonshared.a. These ABI versions come from glibc's Linux xstatver.h
 * for x86, powerpc, and generic (AArch64 and RISC-V).
 */
#if defined(__x86_64__) || defined(__powerpc64__)
enum { stat_version = 1 };
#else
enum { stat_version = 0 };
#endif

#if defined(__powerpc64__)
enum { mknod_version = 1 };
#else
enum { mknod_version = 0 };
#endif

/* Avoid the inline wrappers in older glibc headers. */
struct stat;
struct stat64;
