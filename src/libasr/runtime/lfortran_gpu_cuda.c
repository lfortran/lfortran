#include <cuda_runtime.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef __GLIBC__
#include <malloc.h>
#endif
#if ((defined(__linux__) && defined(__GLIBC__)) || defined(_WIN32)) \
    && !defined(LFORTRAN_CUDA_CPU_EMULATION)
#define LFORTRAN_GPU_HOST_TRACKING 1
#ifdef _WIN32
// The pages are protected with VirtualProtect and the faults are caught by a
// vectored exception handler, the Windows counterparts of mprotect and a
// SIGSEGV handler. The PROT_ values only name the access to grant.
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#define PROT_NONE 0
#define PROT_READ 1
#define PROT_WRITE 2
#else
#include <signal.h>
#include <sys/mman.h>
#include <unistd.h>
#endif
// The host is about to write [p, p + n) other than through a store
// (read() into it): see "Host access tracking".
static void track_host_write(const void *p, size_t n);
#else
// Unused without tracking (the entries are never tracked).
#define PROT_NONE 0
#define PROT_READ 1
#define PROT_WRITE 2
#endif

// We implement the same C API as the Metal runtime
// (lfortran_gpu_runtime.h), but using the CUDA runtime API: NVIDIA's own
// (`--gpu=cuda`), the CPU emulation of it (`--gpu=cuda_cpu`,
// cuda_cpu/cuda_runtime.h) or HIP for AMD GPUs (`--gpu=hip`,
// hip/cuda_runtime.h).

#include "lfortran_gpu_runtime.h"

// What GCC and Clang spell as attributes and builtins, for MSVC (a Windows
// program, whose runtime the driver compiles with cl):
// * LFORTRAN_GPU_TLS: a variable each thread has its own copy of.
// * LFORTRAN_GPU_CONSTRUCTOR(f): defines `static void f(void)`, called before
//   the program, as __attribute__((constructor)) does. MSVC has the C runtime
//   call it from the .CRT$XCU table, as it calls the constructors of C++
//   statics. The table entry has external linkage, and /include keeps it:
//   nothing refers to it, so an optimizing link would otherwise drop it.
// * The spin locks: a test and set as __sync_lock_test_and_set, a release as
//   __sync_lock_release.
#if defined(__GNUC__)
#define LFORTRAN_GPU_TLS __thread
#define LFORTRAN_GPU_CONSTRUCTOR(f) \
    __attribute__((constructor)) static void f(void)
typedef volatile int lfortran_gpu_lock_word;
static int lfortran_gpu_try_lock(lfortran_gpu_lock_word *w) {
    return !__sync_lock_test_and_set(w, 1);
}
static void lfortran_gpu_release(lfortran_gpu_lock_word *w) {
    __sync_lock_release(w);
}
#define LFORTRAN_GPU_HAVE_LOCKS 1
#elif defined(_MSC_VER)
#include <intrin.h>
#define LFORTRAN_GPU_TLS __declspec(thread)
#pragma section(".CRT$XCU", read)
#ifdef __cplusplus
#define LFORTRAN_GPU_EXTERN_C extern "C"
#else
#define LFORTRAN_GPU_EXTERN_C
#endif
#define LFORTRAN_GPU_CONSTRUCTOR(f) \
    static void f(void); \
    __pragma(comment(linker, "/include:lfortran_gpu_ctor_" #f)) \
    LFORTRAN_GPU_EXTERN_C __declspec(allocate(".CRT$XCU")) \
        void (*lfortran_gpu_ctor_##f)(void) = f; \
    static void f(void)
typedef volatile long lfortran_gpu_lock_word;
static int lfortran_gpu_try_lock(lfortran_gpu_lock_word *w) {
    return !_InterlockedExchange(w, 1);
}
static void lfortran_gpu_release(lfortran_gpu_lock_word *w) {
    _InterlockedExchange(w, 0);
}
#define LFORTRAN_GPU_HAVE_LOCKS 1
#else
#define LFORTRAN_GPU_TLS
typedef volatile int lfortran_gpu_lock_word;
#endif

#define MAX_ARGS 32

typedef void (*kernel_func_t)(void);

/*
Launches are asynchronous, and the device keeps what a kernel writes; this is
the same model as the Metal runtime (see lfortran_gpu_metal.m), with the
default stream ordering every copy and launch:

* A buffer argument the kernel may write (LFORTRAN_GPU_WRITE) is resident: it
  has an entry in a table of host ranges, which owns device memory. The host
  bytes are copied in when the entry is not dirty, unless the kernel writes
  all of them first (LFORTRAN_GPU_WRITE_DISCARD); after the launch the
  entry is dirty, a later launch handed the same range uses the same memory
  without a copy, and lfortran_gpu_sync copies every dirty entry back.
* A buffer the kernel only reads is copied in, before the launch on the
  stream; the stream orders that copy after every earlier launch that read
  the memory. When it is a dirty range, the kernel reads the resident memory
  instead. A range of at least KEEP_READ_MIN_BYTES gets an entry that keeps
  the copy (`fresh`) until the next lfortran_gpu_wait or lfortran_gpu_sync:
  the host does not change a range a launch since the last wait reads before
  it waits (gpu_launch_sync.cpp places the waits), so later launches that read
  the range, such as the iterations of a time loop, use the copy without
  copying again. A wait keeps the copies inside the ranges the compiler
  passed to lfortran_gpu_keep right before it, which the host does not change
  until the launches after the wait read them: a time loop whose host reads
  the result of a reduction at every iteration waits there. A smaller range is copied into memory the argument slot of
  its kernel keeps; a later launch of the same kernel handle that is not
  handed the buffer again (the next chunk of a launch that runs in chunks)
  reads what the first one copied, as long as no other handle has used that
  memory since.
* An entry that no launch has used since the wait before the last one, and
  that is not dirty, is forgotten at a wait, and its device memory freed.
* A range that overlaps a dirty one without being the same range makes the
  runtime sync first.
* A scratch buffer, which only the device holds, is the memory its argument
  slot keeps as well. What a launch leaves there is dead once it ends (a part
  the host reads back is read before the next launch is made), and the
  stream runs the launches one after another, so every launch of the kernel
  uses the same memory, however many of them are still pending. The memory
  is zero when the slot gets it, so a kernel can keep a counter there that
  each launch leaves zero, without a copy or a clear at each launch (the
  combination of a reduction of elements of arrays, GpuReduceCombine).
* Memory a launch may still use is freed only at the next sync.

That is the copy memory model, which every device has. A device that shares
the host's memory and can access what the host allocated (an APU such as the
AMD MI300A with XNACK on) has the unified memory model too, where a kernel
uses host memory in place and nothing is copied. It is a special case of the
copy model, with the same table and the same contract:

* A written range is a resident entry whose device memory is the host range
  itself (`in_place`): nothing is allocated, copied in or copied back, and
  lfortran_gpu_sync only waits. The host does not touch a written range
  before the sync, as in the copy model, so no other wait is needed.
* A small range a launch only reads is still copied; a larger one is used
  in place. The host does not change or free a range a pending launch uses
  in place before lfortran_gpu_wait (or lfortran_gpu_sync), which the
  compiler places where the host next does (gpu_launch_sync.cpp).
* lfortran_gpu_discard of a range a pending launch uses in place waits for
  the launch first, since the host frees the memory the kernel uses.

A device with memory of its own that the driver can share with the host page
by page (CUDA managed memory on an NVIDIA GPU that supports concurrent
managed access) has the managed memory model, a special case of the copy
model too. The runtime replaces the program's allocator (the default
allocator of lfortran_intrinsics.c), so that an allocation of at least
MANAGED_MIN_BYTES, such as an allocatable array, is managed memory:

* A range inside a managed allocation is used in place, as in the unified
  model, and has no entry: the driver moves its pages to the device when a
  kernel touches them, and back when the host does, one page at a time.
  Nothing is copied at a launch, and lfortran_gpu_sync only waits.
* The host does not change a range a pending launch reads before
  lfortran_gpu_wait, as in the unified model.
* Freeing managed memory waits for every launch first.
* Smaller allocations, the slots of a reduction (allocated between
  lfortran_gpu_begin_host_allocations and lfortran_gpu_end_host_allocations),
  and memory the allocator did not make (stack and static arrays), keep the
  copy model.

The model is chosen at the first allocation the allocator could make managed
or when the runtime starts, whichever is first: LFORTRAN_GPU_MEMORY=copy,
unified or managed selects one, and auto (the default) selects unified on a
device that is integrated with the host and can access its pageable memory,
managed on an NVIDIA GPU with concurrent managed access, and copy otherwise.
LFORTRAN_GPU_VERBOSE=1 prints the model chosen. In the unified memory model
the runtime makes glibc keep freed memory mapped (keep_freed_memory_mapped);
LFORTRAN_GPU_KEEP_MEMORY=0 leaves malloc as it is.
*/

enum { MAX_RESIDENT = 1024, MAX_DEFERRED = 4096 };

// In the copy model, a range a launch only reads keeps its copy in device
// memory until the next wait when it is at least this many bytes.
static const size_t KEEP_READ_MIN_BYTES = 64 * 1024;

// In the unified memory model, a range a launch only reads is copied when it
// is at most this many bytes, and used in place otherwise.
static const size_t UNIFIED_COPY_MAX_BYTES = 64 * 1024;

typedef struct resident {
    void *host;
    size_t size;
    void *device;
    size_t capacity;
    int dirty;
    int used;
    // `device` is `host` itself: the unified memory model.
    int in_place;
    // `device` holds a copy of the host bytes made since the last wait, which
    // the host has not changed since (the copy model).
    int fresh;
    // lfortran_gpu_keep was called for a range that holds the entry since
    // the last wait: the copy stays fresh past the next one.
    int keep;
    // The wait period (n_waits) in which a launch last used the entry.
    uint64_t last_use;
    // Host access tracking (copy model, LFORTRAN_GPU_TRACK, see
    // "Host access tracking" below): TRACK_NONE, TRACK_READ (the device copy
    // equals the host bytes; the pages [p0, p1) are read-only) or TRACK_LAZY
    // (dirty, the device holds the newer bytes of [p0, p1), which are not
    // accessible to the host; the edges are copied back).
    int track;
    // A launch wrote the entry since the last sync.
    int written;
    char *p0, *p1;
    // The bytes [host, p0) and [p1, host + size) as the device holds them.
    unsigned char *edges;
    size_t head, tail;
} resident;

// Ends the program with a message when `err` is an error.
static void check(cudaError_t err, const char *what);
// Makes the launches recorded for a graph (see "Replay of repeated launch
// sequences" below) before anything else the runtime does on the device.
static void replay_barrier(void);

enum { MEMORY_UNCHOSEN = -1, MEMORY_COPY, MEMORY_UNIFIED, MEMORY_MANAGED };
static int memory_model = MEMORY_UNCHOSEN;
// Whether kernels use host memory in place (the unified memory model)
// rather than copies of it in device memory (the copy model).
static int unified_memory = 0;

// The smallest allocation the managed memory model makes managed memory:
// making managed memory costs much more than malloc (the cache of freed blocks
// below spares a procedure that allocates at every call most of it), and
// copying a smaller range at a launch costs little. But a smaller array that
// the host looks at between kernels (a call of a procedure of the program,
// which the compiler cannot look into) is copied back and forth around every
// kernel, and a decode step full of such arrays was idle on the device for a
// third of its time. So an array of 4 KB and more is managed memory; the
// allocations of less than 1 MiB prefer the device (see managed_alloc).
enum { MANAGED_MIN_BYTES = 4096 };

// The managed allocations, sorted by address.
typedef struct managed_range {
    char *base;
    size_t size;
    // No launch has used the allocation yet.
    int fresh;
} managed_range;
static managed_range *managed = NULL;
static size_t n_managed = 0, managed_capacity = 0;

// The allocations are made and freed by host code, which may run on several
// threads at once.
#if defined(LFORTRAN_GPU_HAVE_LOCKS)
static lfortran_gpu_lock_word managed_lock_word = 0;
static void managed_lock(void) {
    while (!lfortran_gpu_try_lock(&managed_lock_word)) {}
}
static void managed_unlock(void) {
    lfortran_gpu_release(&managed_lock_word);
}
#else
static void managed_lock(void) {}
static void managed_unlock(void) {}
#endif

// The index of the first managed allocation that starts after `p`.
static size_t managed_upper(const void *p) {
    size_t lo = 0, hi = n_managed;
    while (lo < hi) {
        size_t mid = lo + (hi - lo)/2;
        if ((const char *)p < managed[mid].base) hi = mid; else lo = mid + 1;
    }
    return lo;
}

// Whether the `size` bytes at `p` lie inside one managed allocation.
static int managed_contains(const void *p, size_t size) {
    if (n_managed == 0 || size == 0) return 0;
    managed_lock();
    size_t i = managed_upper(p);
    int inside = i > 0 && (const char *)p + size
        <= managed[i - 1].base + managed[i - 1].size;
    managed_unlock();
    return inside;
}

static int managed_record(void *p, size_t size, int fresh) {
    managed_lock();
    if (n_managed == managed_capacity) {
        size_t capacity = managed_capacity ? 2*managed_capacity : 64;
        managed_range *grown = (managed_range *)realloc(managed,
            capacity*sizeof(managed_range));
        if (!grown) {
            managed_unlock();
            return 0;
        }
        managed = grown;
        managed_capacity = capacity;
    }
    size_t i = managed_upper(p);
    memmove(&managed[i + 1], &managed[i], (n_managed - i)*sizeof(managed_range));
    managed[i].base = (char *)p;
    managed[i].size = size;
    managed[i].fresh = fresh;
    n_managed++;
    managed_unlock();
    return 1;
}

// Forgets the managed allocation that starts at `p` and returns its size, or
// returns 0 if there is none.
static size_t managed_forget(void *p) {
    if (n_managed == 0 || !p) return 0;
    managed_lock();
    size_t i = managed_upper(p);
    size_t size = 0;
    if (i > 0 && managed[i - 1].base == (char *)p) {
        size = managed[i - 1].size;
        memmove(&managed[i - 1], &managed[i],
            (n_managed - i)*sizeof(managed_range));
        n_managed--;
    }
    managed_unlock();
    return size;
}

// Whether work was issued to the device since the last time the host waited
// for it: a launch, an asynchronous copy or a prefetch. The host waits for the
// device only then, however often the program asks it to sync.
static int device_busy = 0;

// Prefetches the `size` bytes of managed memory at `p` to `device`, on the
// default stream. CUDA 13 names the destination by a location rather than a
// device number; HIP keeps the device number.
static cudaError_t prefetch_to_device(const void *p, size_t size, int device) {
#if defined(CUDART_VERSION) && CUDART_VERSION >= 13000
    struct cudaMemLocation location;
    memset(&location, 0, sizeof(location));
    location.type = cudaMemLocationTypeDevice;
    location.id = device;
    return cudaMemPrefetchAsync(p, size, location, 0, 0);
#else
    return cudaMemPrefetchAsync(p, size, device, 0);
#endif
}

// The allocations of less than this many bytes are not prefetched but have
// their pages given a home on the device.
enum { MANAGED_PREFETCH_MIN_BYTES = 1 << 20 };

// Makes the `size` bytes of managed memory at `p` live on `device`, and maps
// them for the host: the pages a kernel writes stay on the device while the
// host reads a few of them (the arrays it checks or samples), which are then
// read in place across the bus instead of moved to the memory of the host
// and faulted back by the next kernel. Without this, the small arrays of a
// program that the host looks at between kernels were migrated back and forth,
// and now and then a step of a program took 100 to 600 milliseconds instead of
// 44.
static void prefer_device(const void *p, size_t size, int device) {
#if defined(LFORTRAN_GPU_HIP)
    (void)p; (void)size; (void)device;
#elif defined(CUDART_VERSION) && CUDART_VERSION >= 13000
    struct cudaMemLocation on_device, on_host;
    memset(&on_device, 0, sizeof(on_device));
    memset(&on_host, 0, sizeof(on_host));
    on_device.type = cudaMemLocationTypeDevice;
    on_device.id = device;
    on_host.type = cudaMemLocationTypeHost;
    (void)cudaMemAdvise(p, size, cudaMemAdviseSetPreferredLocation, on_device);
    (void)cudaMemAdvise(p, size, cudaMemAdviseSetAccessedBy, on_host);
#elif defined(CUDART_VERSION)
    (void)cudaMemAdvise(p, size, cudaMemAdviseSetPreferredLocation, device);
    (void)cudaMemAdvise(p, size, cudaMemAdviseSetAccessedBy, cudaCpuDeviceId);
#else
    (void)p; (void)size; (void)device;
#endif
}

// A launch is about to use the `size` bytes at `p`, inside a managed
// allocation. The first launch that uses an allocation moves all of it to the
// device in one go, which is several times faster than the page faults of
// the kernel would (the host has usually just filled it). Later launches
// leave the pages where they are: the host touches few of them in between,
// and prefetching a range whose pages are on the device already costs more
// than the faults it saves.
static void managed_to_device(void *p, size_t size) {
    managed_lock();
    size_t i = managed_upper(p);
    int fresh = i > 0 && managed[i - 1].fresh;
    char *base = fresh ? managed[i - 1].base : NULL;
    size_t length = fresh ? managed[i - 1].size : 0;
    if (fresh) managed[i - 1].fresh = 0;
    managed_unlock();
    if (!fresh) return;
    int device = 0;
    check(cudaGetDevice(&device), "cudaGetDevice");
    check(prefetch_to_device(base, length, device), "cudaMemPrefetchAsync");
    device_busy = 1;
    (void)size;
}


// Fills the `length` bytes at `dst`, the start of or inside a managed
// allocation no launch has used yet, with `fill`, and puts them on the device.
// Filling such an array from the host makes the driver map every page of it on
// the host first (about 20 GB/s) and the first launch then move it all to the
// device. Here the allocation is placed on the device first, and `fill`
// (which reads at most `n` bytes of the data at `offset` into `buffer`, and
// returns the bytes it read) reads into page-locked buffers that are copied to
// the device while the next one is read: about 35 GB/s, and the array is on the
// device when the call returns. Returns the bytes filled, or -1 and nothing
// done when the memory is not such an array or the buffers cannot be made.
typedef int64_t (*lfortran_gpu_fill_t)(void *context, char *buffer,
    int64_t n, int64_t offset);

enum { STAGE_BUFFERS = 4, STAGE_BYTES = 32 << 20 };
static char *stage_buffer[STAGE_BUFFERS];
static cudaEvent_t stage_event[STAGE_BUFFERS];
static lfortran_gpu_lock_word stage_lock_word = 0;
#if defined(LFORTRAN_GPU_HAVE_LOCKS)
static void stage_lock(void) {
    while (!lfortran_gpu_try_lock(&stage_lock_word)) {}
}
static void stage_unlock(void) {
    lfortran_gpu_release(&stage_lock_word);
}
#else
static void stage_lock(void) {}
static void stage_unlock(void) {}
#endif

#ifdef __cplusplus
extern "C"
#endif
int64_t lfortran_gpu_fill_managed(void *dst, int64_t length,
        lfortran_gpu_fill_t fill, void *context) {
#ifdef LFORTRAN_GPU_HOST_TRACKING
    // read() into protected pages fails (EFAULT) instead of faulting.
    if (length > 0) track_host_write(dst, (size_t)length);
#endif
    if (n_managed == 0 || length <= 0) return -1;
    stage_lock();
    int64_t result = -1, done = 0;
    int chunks = 0, device = 0, usable = 0;
    size_t i = 0, size = 0;
    char *base = NULL;
    if (!stage_buffer[0]) {
        for (int i = 0; i < STAGE_BUFFERS; i++) {
            if (cudaMallocHost((void **)&stage_buffer[i], STAGE_BYTES)
                    != cudaSuccess || cudaEventCreate(&stage_event[i])
                    != cudaSuccess) {
                for (int j = 0; j <= i; j++) {
                    if (stage_buffer[j]) cudaFreeHost(stage_buffer[j]);
                    stage_buffer[j] = NULL;
                }
                goto done;
            }
        }
    }
    managed_lock();
    i = managed_upper(dst);
    usable = i > 0 && managed[i - 1].fresh
        && (char *)dst + length <= managed[i - 1].base + managed[i - 1].size;
    base = usable ? managed[i - 1].base : NULL;
    size = usable ? managed[i - 1].size : 0;
    if (usable) managed[i - 1].fresh = 0;
    managed_unlock();
    if (!usable) goto done;
    check(cudaGetDevice(&device), "cudaGetDevice");
    check(prefetch_to_device(base, size, device), "cudaMemPrefetchAsync");
    device_busy = 1;
    while (done < length) {
        int b = chunks % STAGE_BUFFERS;
        // The copy that used the buffer last is finished before it is reused.
        if (chunks >= STAGE_BUFFERS) {
            check(cudaEventSynchronize(stage_event[b]), "cudaEventSynchronize");
        }
        int64_t n = length - done;
        if (n > STAGE_BYTES) n = STAGE_BYTES;
        int64_t got = fill(context, stage_buffer[b], n, done);
        if (got <= 0) break;
        check(cudaMemcpyAsync((char *)dst + done, stage_buffer[b], (size_t)got,
            cudaMemcpyHostToDevice, 0), "cudaMemcpyAsync H2D");
        check(cudaEventRecord(stage_event[b], 0), "cudaEventRecord");
        done += got;
        chunks++;
        if (got < n) break;
    }
    // Every copy is finished before the buffers are used again or the caller
    // looks at the data.
    for (int j = 0; j < STAGE_BUFFERS && j < chunks; j++) {
        check(cudaEventSynchronize(stage_event[j]), "cudaEventSynchronize");
    }
    result = done;
done:
    stage_unlock();
    return result;
}

static size_t managed_size(void *p) {
    if (n_managed == 0 || !p) return 0;
    managed_lock();
    size_t i = managed_upper(p);
    size_t size = i > 0 && managed[i - 1].base == (char *)p
        ? managed[i - 1].size : 0;
    managed_unlock();
    return size;
}

typedef struct slot_cache {
    void *buffers[MAX_ARGS];
    size_t capacities[MAX_ARGS];
    // The kernel handle whose read-only buffer the memory holds a copy of,
    // or NULL.
    const void *filled_by[MAX_ARGS];
} slot_cache;

// Registry for pre-compiled CUDA kernels, one entry for each kernel a
// translation unit registers, however many there are. An entry is never
// moved, since a loaded kernel keeps a pointer to its cache.
typedef struct kernel_entry {
    const char *name;
    kernel_func_t func;
    // A second version of the kernel, held to fewer registers so that more
    // of its blocks share a multiprocessor (the kernel source registers it
    // with lfortran_gpu_register_kernel_variant), or NULL. `occupancy`
    // holds how many blocks of `occupancy_threads` threads of each version
    // share one (launch_version).
    kernel_func_t variant;
    int occupancy_threads;
    int occupancy[2];
    slot_cache cache;
} kernel_entry;
static kernel_entry **kernel_registry = NULL;
static int n_registered = 0;
static int registry_capacity = 0;

static resident entries[MAX_RESIDENT];
static int n_entries = 0;
static void *deferred_free[MAX_DEFERRED];
static int n_deferred = 0;
static uint64_t n_syncs = 0;
// The waits and syncs so far: the host may change what launches read only
// between them.
static uint64_t n_waits = 0;

// Kernel code declares this function with C linkage, and a unit test
// compiles this file as C++ next to such a declaration.
#ifdef __cplusplus
extern "C"
#endif
void lfortran_gpu_register_kernel(const char *name, kernel_func_t func) {
    if (n_registered == registry_capacity) {
        int capacity = registry_capacity ? 2 * registry_capacity : 64;
        kernel_entry **grown = (kernel_entry**)realloc(kernel_registry,
            capacity * sizeof(kernel_entry*));
        if (!grown) {
            fprintf(stderr, "lfortran_gpu_register_kernel: out of memory\n");
            exit(1);
        }
        kernel_registry = grown;
        registry_capacity = capacity;
    }
    kernel_entry *entry = (kernel_entry*)calloc(1, sizeof(kernel_entry));
    if (!entry) {
        fprintf(stderr, "lfortran_gpu_register_kernel: out of memory\n");
        exit(1);
    }
    entry->name = name;
    entry->func = func;
    kernel_registry[n_registered++] = entry;
}

// The kernel registered last under `name` has a second version, `func`.
#ifdef __cplusplus
extern "C"
#endif
void lfortran_gpu_register_kernel_variant(const char *name,
        kernel_func_t func) {
    for (int i = n_registered; i-- > 0;) {
        if (strcmp(kernel_registry[i]->name, name) == 0) {
            kernel_registry[i]->variant = func;
            return;
        }
    }
}

typedef struct scalar_arg {
    void *data;
    size_t size;
} scalar_arg;

struct lfortran_gpu_ctx {
    int device_id;
};

enum { ARG_NONE = 0, ARG_BUFFER, ARG_SCALAR, ARG_SCRATCH };

struct lfortran_gpu_kernel {
    kernel_func_t func;
    kernel_entry *entry;
    lfortran_gpu_ctx *ctx;
    void *buffer_host_ptrs[MAX_ARGS];
    void *buffer_device_ptrs[MAX_ARGS];
    size_t buffer_sizes[MAX_ARGS];
    int access[MAX_ARGS];
    scalar_arg scalar_args[MAX_ARGS];
    int kind[MAX_ARGS];
    // Whether the read-only buffer argument has been copied into the memory
    // of its slot since it was set.
    int copied[MAX_ARGS];
    int n_args;
    slot_cache *cache;
};

static void check(cudaError_t err, const char *what) {
    if (err != cudaSuccess) {
        fprintf(stderr, "lfortran_gpu: %s failed: %s\n", what,
            cudaGetErrorString(err));
        exit(1);
    }
}

// How many times the host waited for the device: a freed block is reused once
// the host has waited since it was freed.
static uint64_t sync_epoch = 0;

static void device_synchronize(void) {
    replay_barrier();
    if (!device_busy) return;
    device_busy = 0;
    check(cudaDeviceSynchronize(), "cudaDeviceSynchronize");
    sync_epoch++;
}

// Device memory comes from a cache of freed blocks, since cudaMalloc and
// cudaFree cost tens of microseconds and the device heap is rebuilt at every
// call of a procedure that has a temporary array. A block is rounded up to a
// size class (four to each power of two) and returned to its class when it is
// freed; it goes back to the driver only when the cache is full, when it is
// too large to cache, or when the driver is out of memory.
enum { POOL_MIN_BYTES = 512, POOL_CLASSES = 128 };
static const size_t POOL_MAX_BLOCK_BYTES = (size_t)256 << 20;
static const size_t POOL_MAX_CACHED_BYTES = (size_t)2048 << 20;

typedef struct device_block {
    void *ptr;
    size_t size;
} device_block;

// The blocks the driver handed out and that are not freed yet, in a hash table
// (open addressing, keyed by address): the size of a block is not known when
// it is freed.
static device_block *live_blocks = NULL;
static size_t live_capacity = 0;
static size_t n_live = 0;
static device_block free_blocks[POOL_CLASSES][1024];
static int n_free_blocks[POOL_CLASSES];
static size_t cached_bytes = 0;

static size_t block_slot(const void *p, size_t capacity) {
    uintptr_t a = (uintptr_t)p;
    a ^= a >> 17;
    a *= (uintptr_t)0x9E3779B97F4A7C15ull;
    return (size_t)(a >> 7) & (capacity - 1);
}

static void live_insert(void *p, size_t size) {
    if ((n_live + 1) * 2 > live_capacity) {
        size_t capacity = live_capacity ? 2 * live_capacity : 1024;
        device_block *grown = (device_block*)calloc(capacity,
            sizeof(device_block));
        if (!grown) {
            fprintf(stderr, "lfortran_gpu: out of memory\n");
            exit(1);
        }
        for (size_t i = 0; i < live_capacity; i++) {
            if (!live_blocks[i].ptr) continue;
            size_t j = block_slot(live_blocks[i].ptr, capacity);
            while (grown[j].ptr) j = (j + 1) & (capacity - 1);
            grown[j] = live_blocks[i];
        }
        free(live_blocks);
        live_blocks = grown;
        live_capacity = capacity;
    }
    size_t j = block_slot(p, live_capacity);
    while (live_blocks[j].ptr) j = (j + 1) & (live_capacity - 1);
    live_blocks[j].ptr = p;
    live_blocks[j].size = size;
    n_live++;
}

// Removes the block at `p` from the table and returns its size, or 0.
static size_t live_remove(void *p) {
    if (!live_capacity) return 0;
    size_t j = block_slot(p, live_capacity);
    while (live_blocks[j].ptr) {
        if (live_blocks[j].ptr == p) {
            size_t size = live_blocks[j].size;
            live_blocks[j].ptr = NULL;
            n_live--;
            // Shift back the entries that probed past the hole.
            size_t hole = j;
            for (size_t k = (j + 1) & (live_capacity - 1); live_blocks[k].ptr;
                    k = (k + 1) & (live_capacity - 1)) {
                size_t home = block_slot(live_blocks[k].ptr, live_capacity);
                if (((k - home) & (live_capacity - 1))
                        >= ((k - hole) & (live_capacity - 1))) {
                    live_blocks[hole] = live_blocks[k];
                    live_blocks[k].ptr = NULL;
                    hole = k;
                }
            }
            return size;
        }
        j = (j + 1) & (live_capacity - 1);
    }
    return 0;
}

// The size class of `size` and the size of the blocks in it.
static int pool_class(size_t size, size_t *block_size) {
    size_t n = POOL_MIN_BYTES;
    int c = 0;
    while (n < size) {
        // Four classes to each power of two: n, 5n/4, 3n/2, 7n/4.
        size_t step = n / 4 ? n / 4 : 1;
        for (int i = 0; i < 4 && n < size; i++) { n += step; c++; }
        if (n < size && n > ((size_t)1 << 62)) break;
    }
    *block_size = n;
    return c;
}

static void pool_flush(void) {
    for (int c = 0; c < POOL_CLASSES; c++) {
        for (int i = 0; i < n_free_blocks[c]; i++) {
            (void)cudaFree(free_blocks[c][i].ptr);
        }
        n_free_blocks[c] = 0;
    }
    cached_bytes = 0;
}

static void* device_alloc(size_t size) {
    if (size == 0) size = 1;
    size_t block_size = size;
    int c = -1;
    if (size <= POOL_MAX_BLOCK_BYTES) {
        c = pool_class(size, &block_size);
        if (c >= POOL_CLASSES) c = -1;
    }
    if (c >= 0 && n_free_blocks[c] > 0) {
        device_block b = free_blocks[c][--n_free_blocks[c]];
        cached_bytes -= b.size;
        live_insert(b.ptr, b.size);
        return b.ptr;
    }
    void *d_ptr = NULL;
    cudaError_t err = cudaMalloc(&d_ptr, block_size);
    if (err != cudaSuccess && cached_bytes > 0) {
        pool_flush();
        err = cudaMalloc(&d_ptr, block_size);
    }
    check(err, "cudaMalloc");
    live_insert(d_ptr, block_size);
    return d_ptr;
}

// Gives the block at `d_ptr` back: to the cache, or to the driver.
static void device_release(void *d_ptr) {
    size_t block_size = live_remove(d_ptr);
    if (block_size == 0) {
        check(cudaFree(d_ptr), "cudaFree");
        return;
    }
    size_t unused;
    int c = block_size <= POOL_MAX_BLOCK_BYTES
        ? pool_class(block_size, &unused) : -1;
    if (c < 0 || c >= POOL_CLASSES || n_free_blocks[c] == 1024
            || cached_bytes + block_size > POOL_MAX_CACHED_BYTES) {
        check(cudaFree(d_ptr), "cudaFree");
        return;
    }
    free_blocks[c][n_free_blocks[c]].ptr = d_ptr;
    free_blocks[c][n_free_blocks[c]].size = block_size;
    n_free_blocks[c]++;
    cached_bytes += block_size;
}

static void sync_all(void);
// Whether a launch since the last wait reads host memory in place.
static int pending_in_place_reads = 0;

// Frees device memory at the next sync, when no launch can use it anymore.
static void free_later(void *d_ptr) {
    if (!d_ptr) return;
    if (n_deferred == MAX_DEFERRED) sync_all();
    deferred_free[n_deferred++] = d_ptr;
}

static int overlaps(const void *a, size_t na, const void *b, size_t nb) {
    const char *pa = (const char *)a, *pb = (const char *)b;
    return na > 0 && nb > 0 && pa < pb + nb && pb < pa + na;
}

static int find_entry(void *host) {
    for (int i = 0; i < n_entries; i++) {
        if (entries[i].used && entries[i].host == host) return i;
    }
    return -1;
}

/*
Host access tracking (copy model; LFORTRAN_GPU_TRACK=1).

In the copy model a wait makes every copy stale (the host may have changed
any range) and a sync copies back everything the kernels wrote (the host may
read any of it). For a program whose host touches little of what the kernels
use -- the weights of a model, which the host writes once, and its state
(KV cache, recurrent state), which the host never reads -- both are
wasted: the whole working set crosses the bus at every wait.

Tracking lets the MMU tell the runtime what the host touches, page by page,
as the driver does for managed memory. For an entry of at least
TRACK_MIN_BYTES, the whole pages inside its range, [p0, p1), are protected;
the partial pages at its edges, [host, p0) and [p1, host + size), which may
hold other data, are handled by copying (they are a few KiB at most):

* TRACK_READ: the device copy equals the host bytes, and [p0, p1) is
  read-only. A write by the host faults: the pages are made writable again
  and the copy is stale (`fresh` = 0). The edges are compared with what the
  device holds at the next wait. Otherwise the copy stays fresh across waits
  (a read-only array is copied in once) and the entry is not forgotten.
* TRACK_LAZY: a sync does not copy back [p0, p1) of a dirty entry, which
  stays dirty, and makes it inaccessible; only its edges are copied back. An
  access by the host faults, and the handler copies [p0, p1) back (on the
  default stream, after the launches pending on it) and makes the entry
  TRACK_READ, with the edges the host has since changed copied to the
  device. Until then, launches use the device memory without a copy in.

A sync that the runtime makes for itself (an overlap, an eviction, a free)
copies everything back as before (sync_eager); only the GpuSync the compiler
places (lfortran_gpu_sync) is lazy. Overlapping tracked ranges are not
allowed: an entry whose pages overlap another tracked entry is not tracked.
A freed allocation (the allocator hook) and a file read into an array (the
fill hook) untrack what they cover first, since the kernel cannot write
protected pages for read() (EFAULT, not a fault).
*/
enum { TRACK_NONE = 0, TRACK_READ = 1, TRACK_LAZY = 2 };
static const size_t TRACK_MIN_BYTES = 256 * 1024;

#ifdef LFORTRAN_GPU_HOST_TRACKING
static int track_on = -1;
static size_t track_page = 4096;
// Handles a fault of the host at `a`: 1 when `a` is in a tracked range.
static int track_handle_fault(char *a);

#ifdef _WIN32
static LONG CALLBACK track_exception(PEXCEPTION_POINTERS info) {
    EXCEPTION_RECORD *r = info->ExceptionRecord;
    // ExceptionInformation[1] is the address the access was to.
    if (r->ExceptionCode == EXCEPTION_ACCESS_VIOLATION
            && r->NumberParameters >= 2
            && track_handle_fault((char *)r->ExceptionInformation[1])) {
        return EXCEPTION_CONTINUE_EXECUTION;
    }
    // Not ours: the next handler, or the default action.
    return EXCEPTION_CONTINUE_SEARCH;
}

static int track_install(void) {
    SYSTEM_INFO si;
    GetSystemInfo(&si);
    track_page = (size_t)si.dwPageSize;
    // First in the chain, as a SIGSEGV handler runs before anything else.
    return AddVectoredExceptionHandler(1, track_exception) != NULL;
}

static void track_protect(resident *e, int prot) {
    DWORD access = prot == PROT_NONE ? PAGE_NOACCESS
        : (prot & PROT_WRITE) ? PAGE_READWRITE : PAGE_READONLY;
    DWORD previous;
    if (!VirtualProtect(e->p0, (size_t)(e->p1 - e->p0), access, &previous)) {
        fprintf(stderr, "lfortran_gpu: VirtualProtect failed (error %lu)\n",
            (unsigned long)GetLastError());
        abort();
    }
}
#else
static struct sigaction track_previous_segv;

static void track_fault(int sig, siginfo_t *info, void *context) {
    if (track_handle_fault((char *)info->si_addr)) return;
    // Not ours: the previous handler, or the default action.
    if (track_previous_segv.sa_flags & SA_SIGINFO) {
        track_previous_segv.sa_sigaction(sig, info, context);
    } else if (track_previous_segv.sa_handler != SIG_IGN
            && track_previous_segv.sa_handler != SIG_DFL) {
        track_previous_segv.sa_handler(sig);
    } else {
        signal(SIGSEGV, SIG_DFL);   // the access faults again and ends the program
    }
}

static int track_install(void) {
    track_page = (size_t)sysconf(_SC_PAGESIZE);
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_sigaction = track_fault;
    sa.sa_flags = SA_SIGINFO | SA_NODEFER;
    sigemptyset(&sa.sa_mask);
    return sigaction(SIGSEGV, &sa, &track_previous_segv) == 0;
}

static void track_protect(resident *e, int prot) {
    if (mprotect(e->p0, (size_t)(e->p1 - e->p0), prot) != 0) {
        perror("lfortran_gpu: mprotect");
        abort();
    }
}
#endif

static int tracking(void) {
    if (track_on < 0) {
        const char *value = getenv("LFORTRAN_GPU_TRACK");
        track_on = value && value[0] == '1' && !unified_memory;
        if (track_on && !track_install()) track_on = 0;
    }
    return track_on;
}

// The live allocations of at least TRACK_MIN_BYTES the program made through
// its allocator (the allocator hook): only their memory is tracked. Stack and
// static storage is not: it is reused without a free the runtime sees, which
// would leave stale protections behind (a local of the main program, still
// protected while the process exits).
enum { TRACK_MAX_ALLOCATIONS = 16384 };
typedef struct track_allocation {
    char *p;
    size_t size;
} track_allocation;
static track_allocation track_allocations[TRACK_MAX_ALLOCATIONS];
static int n_track_allocations = 0;

static int track_wanted(void) {
    static int wanted = -1;
    if (wanted < 0) {
        const char *value = getenv("LFORTRAN_GPU_TRACK");
        wanted = value && value[0] == '1';
    }
    return wanted;
}

static void track_record_allocation(void *p, size_t size) {
    if (!p || size < TRACK_MIN_BYTES || !track_wanted()) return;
    if (n_track_allocations == TRACK_MAX_ALLOCATIONS) return;
    track_allocations[n_track_allocations].p = (char *)p;
    track_allocations[n_track_allocations].size = size;
    n_track_allocations++;
}

// Forgets the recorded allocation at `p` and returns its size: 0 when `p` is
// not recorded (too small, or allocated before tracking was asked for).
static size_t track_drop_allocation(void *p) {
    for (int i = 0; i < n_track_allocations; i++) {
        if (track_allocations[i].p == (char *)p) {
            size_t size = track_allocations[i].size;
            track_allocations[i] = track_allocations[--n_track_allocations];
            return size;
        }
    }
    return 0;
}

static int track_allocated(const void *host, size_t size) {
    const char *h = (const char *)host;
    for (int i = 0; i < n_track_allocations; i++) {
        const track_allocation *a = &track_allocations[i];
        if (h >= a->p && h + size <= a->p + a->size) return 1;
    }
    return 0;
}

// Sets p0, p1 and the edge sizes; 0 when the entry is too small to track, is
// not inside an allocation of the program, or its pages overlap those of
// another tracked entry.
static int track_span(resident *e) {
    if (!tracking() || e->in_place || e->size < TRACK_MIN_BYTES) return 0;
    if (!track_allocated(e->host, e->size)) return 0;
    uintptr_t lo = (uintptr_t)e->host, hi = lo + e->size;
    uintptr_t p0 = (lo + track_page - 1) & ~(uintptr_t)(track_page - 1);
    uintptr_t p1 = hi & ~(uintptr_t)(track_page - 1);
    if (p1 <= p0 || p1 - p0 < TRACK_MIN_BYTES / 2) return 0;
    for (int i = 0; i < n_entries; i++) {
        resident *o = &entries[i];
        if (o == e || !o->used || o->track == TRACK_NONE) continue;
        if ((uintptr_t)o->p0 < p1 && p0 < (uintptr_t)o->p1) return 0;
    }
    size_t head = p0 - lo, tail = hi - p1;
    if (!e->edges || e->head + e->tail < head + tail) {
        free(e->edges);
        e->edges = (unsigned char *)malloc(head + tail ? head + tail : 1);
        if (!e->edges) return 0;
    }
    e->p0 = (char *)p0;
    e->p1 = (char *)p1;
    e->head = head;
    e->tail = tail;
    return 1;
}

static void edges_save(resident *e) {
    memcpy(e->edges, e->host, e->head);
    memcpy(e->edges + e->head, e->p1, e->tail);
}

static int edges_changed(resident *e) {
    return memcmp(e->edges, e->host, e->head) != 0
        || memcmp(e->edges + e->head, e->p1, e->tail) != 0;
}

// Copies the edges the host has changed to the device (the device held
// `edges`), so that the device copy equals the host bytes again.
static void edges_upload(resident *e) {
    char *d = (char *)e->device;
    if (memcmp(e->edges, e->host, e->head) != 0) {
        replay_barrier();
        check(cudaMemcpy(d, e->host, e->head, cudaMemcpyHostToDevice),
            "cudaMemcpy H2D");
    }
    if (memcmp(e->edges + e->head, e->p1, e->tail) != 0) {
        replay_barrier();
        check(cudaMemcpy(d + (e->p1 - (char *)e->host), e->p1, e->tail,
            cudaMemcpyHostToDevice), "cudaMemcpy H2D");
    }
    edges_save(e);
}

// After a copy in: the device copy equals the host bytes.
static void track_read(resident *e) {
    if (e->track == TRACK_READ) return;
    if (e->track == TRACK_NONE && !track_span(e)) return;
    edges_save(e);
    track_protect(e, PROT_READ);
    e->track = TRACK_READ;
}

// The host may access the range freely again. A lazy entry's bytes are
// copied back first when `copy_back`, and are dropped otherwise (the host is
// freeing them).
static void untrack(resident *e, int copy_back) {
    if (e->track == TRACK_NONE) return;
    track_protect(e, PROT_READ | PROT_WRITE);
    if (e->track == TRACK_LAZY) {
        if (copy_back) {
            replay_barrier();
            check(cudaMemcpy(e->p0, (char *)e->device
                + (e->p0 - (char *)e->host), (size_t)(e->p1 - e->p0),
                cudaMemcpyDeviceToHost), "cudaMemcpy D2H");
            // The edges the host changed since the sync win.
            edges_upload(e);
            e->dirty = 0;
            e->fresh = 1;
        } else {
            e->dirty = 0;
            e->fresh = 0;
        }
    } else {
        e->fresh = 0;
    }
    e->track = TRACK_NONE;
}

// Untracks every tracked entry but `except` whose range overlaps the range.
static void untrack_overlapping(const void *host, size_t size,
        resident *except, int copy_back) {
    for (int i = 0; i < n_entries; i++) {
        resident *e = &entries[i];
        if (e == except || !e->used || e->track == TRACK_NONE) continue;
        if (overlaps(e->host, e->size, host, size)) untrack(e, copy_back);
    }
}

static int track_handle_fault(char *a) {
    for (int i = 0; i < n_entries; i++) {
        resident *e = &entries[i];
        if (!e->used || e->track == TRACK_NONE || a < e->p0 || a >= e->p1) {
            continue;
        }
        if (e->track == TRACK_LAZY) {
            // The host needs the bytes: copy them back and keep tracking
            // writes (a write faults again, as TRACK_READ).
            untrack(e, 1);
            track_read(e);
        } else {
            // A write: the device copy is stale.
            untrack(e, 0);
        }
        return 1;
    }
    return 0;
}

static void track_host_write(const void *p, size_t n) {
    if (track_on <= 0) return;
    for (int i = 0; i < n_entries; i++) {
        resident *e = &entries[i];
        if (!e->used || e->track == TRACK_NONE) continue;
        if (!overlaps(e->host, e->size, p, n)) continue;
        untrack(e, 1);
        e->fresh = 0;
    }
}

// The allocator frees `ptr`: what launches left in it is dead.
static void track_forget_allocation(void *ptr) {
    // Called for every free: only a recorded (large) allocation has tracked
    // entries.
    if (!ptr || n_track_allocations == 0) return;
    size_t size = track_drop_allocation(ptr);
    if (size == 0) return;
    if (track_on <= 0) return;
    for (int i = 0; i < n_entries; i++) {
        resident *e = &entries[i];
        if (e->used && overlaps(e->host, e->size, ptr, size)) {
            untrack(e, 0);
            e->dirty = 0;
            e->fresh = 0;
        }
    }
}
#else
static int tracking(void) { return 0; }
static void track_read(resident *e) { (void)e; }
static void untrack(resident *e, int copy_back) { (void)e; (void)copy_back; }
static void untrack_overlapping(const void *host, size_t size,
        resident *except, int copy_back) {
    (void)host; (void)size; (void)except; (void)copy_back;
}
static int track_span(resident *e) { (void)e; return 0; }
static void edges_save(resident *e) { (void)e; }
static int edges_changed(resident *e) { (void)e; return 0; }
static void edges_upload(resident *e) { (void)e; }
static void track_protect(resident *e, int prot) { (void)e; (void)prot; }
#endif

static void remove_entry(int i) {
    untrack(&entries[i], 0);
    free(entries[i].edges);
    if (!entries[i].in_place) free_later(entries[i].device);
    memset(&entries[i], 0, sizeof(resident));
}

static void end_wait_period(void);

// Waits for the device and makes the host bytes current. `lazy`: a dirty
// entry that can be tracked stays on the device (TRACK_LAZY) instead.
static void sync_mode(int lazy) {
    replay_barrier();
    n_syncs++;
    pending_in_place_reads = 0;
    device_synchronize();
    end_wait_period();
    for (int i = 0; i < n_entries; i++) {
        resident *e = &entries[i];
        if (!e->used || !e->dirty) continue;
        if (e->in_place) { e->dirty = 0; continue; }
        if (lazy && tracking()
                && (e->track == TRACK_LAZY || track_span(e))) {
            // Nothing new since the last sync: the host has the edges.
            if (e->track == TRACK_LAZY && !e->written) continue;
            // The device wrote the edges: copy them back (they are not
            // protected); the host may read them without a fault.
            char *d = (char *)e->device;
            if (e->head) check(cudaMemcpy(e->host, d, e->head,
                cudaMemcpyDeviceToHost), "cudaMemcpy D2H");
            if (e->tail) check(cudaMemcpy(e->p1, d + (e->p1 - (char *)e->host),
                e->tail, cudaMemcpyDeviceToHost), "cudaMemcpy D2H");
            edges_save(e);
            if (e->track != TRACK_LAZY) track_protect(e, PROT_NONE);
            e->track = TRACK_LAZY;
            e->written = 0;
            continue;   // stays dirty
        }
        e->written = 0;
        // The device holds the newer bytes of the whole range (a launch that
        // writes a lazy entry first gets the edges the host changed).
        if (e->track != TRACK_NONE) {
            track_protect(e, PROT_READ | PROT_WRITE);
            e->track = TRACK_NONE;
        }
        untrack_overlapping(e->host, e->size, e, 1);
        check(cudaMemcpy(e->host, e->device, e->size, cudaMemcpyDeviceToHost),
            "cudaMemcpy D2H");
        e->dirty = 0;
    }
    for (int i = 0; i < n_deferred; i++) {
        device_release(deferred_free[i]);
    }
    n_deferred = 0;
}

static void sync_all(void) {
    sync_mode(0);
}

static int overlaps_dirty(void *host, size_t size) {
    for (int i = 0; i < n_entries; i++) {
        resident *e = &entries[i];
        if (!e->used || !e->dirty) continue;
        if (e->host == host && e->size == size) continue;
        if (overlaps(e->host, e->size, host, size)) return 1;
    }
    return 0;
}

// The entry of the host range `host` of `size` bytes, made if there is none.
static resident* entry_for(void *host, size_t size) {
    int i = find_entry(host);
    if (i >= 0 && entries[i].size != size) {
        if (entries[i].dirty) sync_all();
        untrack(&entries[i], 0);
        entries[i].size = size;
        entries[i].fresh = 0;
    }
    if (i < 0) {
        for (int j = 0; j < n_entries; j++) {
            if (!entries[j].used) { i = j; break; }
        }
        if (i < 0) {
            if (n_entries == MAX_RESIDENT) {
                sync_all();
                for (int j = 0; j < n_entries; j++) remove_entry(j);
                n_entries = 0;
            }
            i = n_entries++;
        }
        entries[i].host = host;
        entries[i].size = size;
        entries[i].used = 1;
    }
    entries[i].last_use = n_waits;
    return &entries[i];
}

// After a wait the host may change any range but those it was told to keep
// (lfortran_gpu_keep), so no other copy is fresh. An entry unused in the
// last two wait periods that holds nothing the host lacks is forgotten: the
// program may have freed its host range.
static void end_wait_period(void) {
    for (int i = 0; i < n_entries; i++) {
        resident *e = &entries[i];
        if (!e->used) continue;
        // A tracked copy stays fresh until the host writes its pages (a
        // fault) or its edges (compared when a launch uses it next).
        if (e->track != TRACK_NONE) {
            e->keep = 0;
            continue;
        }
        if (!e->keep) e->fresh = 0;
        e->keep = 0;
        if (!e->dirty && e->last_use + 1 < n_waits) {
            remove_entry(i);
        }
    }
    n_waits++;
}

// In the unified memory model: the entry `e` uses its host range in place.
// No advice is given to the driver: on an MI300A,
// hipMemAdvise(SetPreferredLocation) made kernels that use host memory in
// place erratic, from full speed in one run to 1-3 GB/s in the next.
static void* use_in_place(resident *e) {
    e->device = e->host;
    e->capacity = e->size;
    e->in_place = 1;
    return e->device;
}

// A copy in from pageable memory runs at about half the speed of one from
// page-locked memory (5.3 vs 12.3 GB/s on an RTX A6000 under WSL2), so a large
// one goes through a ring of page-locked buffers: the host copies a chunk into
// a buffer while the device copies the previous one in. When it returns the
// host bytes have been taken, as with a copy from pageable memory.
// LFORTRAN_GPU_PINNED=1 turns it on (experiment).
enum { UPLOAD_BUFFERS = 4, UPLOAD_BYTES = 16 << 20 };
static const size_t UPLOAD_STAGED_MIN_BYTES = (size_t)1 << 20;
static char *upload_buffer[UPLOAD_BUFFERS];
static cudaEvent_t upload_event[UPLOAD_BUFFERS];
static int upload_pending[UPLOAD_BUFFERS];
static int upload_next = 0;

static void copy_in(void *device, const void *host, size_t size) {
    static int staged = -1;
    if (staged < 0) {
        const char *value = getenv("LFORTRAN_GPU_PINNED");
        staged = value && value[0] == '1';
        for (int i = 0; staged && i < UPLOAD_BUFFERS; i++) {
            if (cudaMallocHost((void **)&upload_buffer[i], UPLOAD_BYTES)
                    != cudaSuccess
                    || cudaEventCreate(&upload_event[i]) != cudaSuccess) {
                staged = 0;
            }
        }
    }
    replay_barrier();
    if (!staged || size < UPLOAD_STAGED_MIN_BYTES) {
        check(cudaMemcpyAsync(device, host, size, cudaMemcpyHostToDevice, 0),
            "cudaMemcpyAsync H2D");
        device_busy = 1;
        return;
    }
    for (size_t done = 0; done < size;) {
        int b = upload_next;
        upload_next = (upload_next + 1) % UPLOAD_BUFFERS;
        if (upload_pending[b]) {
            check(cudaEventSynchronize(upload_event[b]), "cudaEventSynchronize");
        }
        size_t n = size - done < UPLOAD_BYTES ? size - done : (size_t)UPLOAD_BYTES;
        memcpy(upload_buffer[b], (const char *)host + done, n);
        check(cudaMemcpyAsync((char *)device + done, upload_buffer[b], n,
            cudaMemcpyHostToDevice, 0), "cudaMemcpyAsync H2D");
        check(cudaEventRecord(upload_event[b], 0), "cudaEventRecord");
        upload_pending[b] = 1;
        done += n;
    }
    device_busy = 1;
}

// `discard`: the kernel writes all of the range before it reads it, so the
// host bytes are not copied in.
static void* resident_for_write(void *host, size_t size, int discard) {
    resident *e = entry_for(host, size);
    if (unified_memory) {
        e->dirty = 1;
        return use_in_place(e);
    }
    untrack_overlapping(host, size, e, 1);
    e->written = 1;
    if (e->track == TRACK_LAZY) {
        // Dirty: the device holds the range, but for the edges the host has
        // changed since the sync.
        if (edges_changed(e)) edges_upload(e);
        return e->device;
    }
    if (e->track == TRACK_READ) {
        // The device copy equals the host bytes (with the edges brought up to
        // date); the kernel writes it, so the host bytes go stale.
        if (e->fresh && edges_changed(e)) edges_upload(e);
        track_protect(e, PROT_READ | PROT_WRITE);
        e->track = TRACK_NONE;
    }
    if (e->dirty) return e->device;
    if (!e->device || e->capacity < size) {
        free_later(e->device);
        e->device = device_alloc(size);
        e->capacity = size;
        e->fresh = 0;
    }
    if (!discard && !e->fresh) copy_in(e->device, host, size);
    e->dirty = 1;
    e->fresh = 0;
    return e->device;
}

// In the copy model: device memory that holds the host range, which a
// launch only reads, copied in unless the copy made since the last wait is
// there already.
static void* kept_read(void *host, size_t size) {
    resident *e = entry_for(host, size);
    if (!e->device || e->capacity < size) {
        free_later(e->device);
        e->device = device_alloc(size);
        e->capacity = size;
        e->fresh = 0;
    }
    if (e->track == TRACK_READ && e->fresh && edges_changed(e)) {
        edges_upload(e);
    }
    if (!e->fresh) {
        copy_in(e->device, host, size);
        e->fresh = 1;
        // From pageable memory the copy has taken the host bytes when it
        // returns: from now on a host write makes the copy stale.
        track_read(e);
    }
    return e->device;
}

static void* dirty_resident(void *host, size_t size) {
    int i = find_entry(host);
    if (i < 0 || !entries[i].dirty || entries[i].size != size) return NULL;
    resident *e = &entries[i];
    if (e->track == TRACK_LAZY && edges_changed(e)) edges_upload(e);
    return e->device;
}

// The memory argument `idx` of a kernel keeps for what it only reads, or
// for its scratch buffer.
static void* slot_buffer(slot_cache *cache, int idx, size_t size) {
    if (cache->buffers[idx] && cache->capacities[idx] >= size) {
        return cache->buffers[idx];
    }
    free_later(cache->buffers[idx]);
    size_t length = size;
    if (cache->capacities[idx] * 2 > length) {
        length = cache->capacities[idx] * 2;
    }
    cache->buffers[idx] = device_alloc(length);
    cache->capacities[idx] = length;
    return cache->buffers[idx];
}


// Small arrays a launch only reads, such as the weights of one layer of a
// model, are copied to the device once and kept: the host bytes are compared
// with a shadow of what the device holds, which costs a few nanoseconds, and
// the copy is made again only when they differ. A copy for each launch costs
// a stream operation each, which leaves the device idle between the kernels
// of a short sequence. The entries live until the runtime shuts down.
enum { SMALL_READ_ENTRIES = 4096 };
static const size_t SMALL_READ_MAX_BYTES = 16 * 1024;
static const size_t SMALL_READ_MAX_TOTAL_BYTES = (size_t)64 << 20;
typedef struct small_read_entry {
    const void *host;
    size_t size;
    void *device;
    void *shadow;
} small_read_entry;
static small_read_entry small_reads[SMALL_READ_ENTRIES];
static size_t small_read_bytes = 0;

// The device copy of the `size` bytes at `host`, up to date, or NULL when the
// range is not kept (too large, or no room).
static void* small_read(const void *host, size_t size) {
    // LFORTRAN_GPU_SMALL_READS=0 turns the cache off.
    static int enabled = -1;
    if (enabled < 0) {
        const char *value = getenv("LFORTRAN_GPU_SMALL_READS");
        enabled = !(value && value[0] == '0');
    }
    if (!enabled || size > SMALL_READ_MAX_BYTES) return NULL;
    size_t h = ((uintptr_t)host >> 4) * 11400714819323198485ull;
    h = (h >> 20) & (SMALL_READ_ENTRIES - 1);
    for (size_t probe = 0; probe < 16; probe++) {
        small_read_entry *e = &small_reads[(h + probe) & (SMALL_READ_ENTRIES - 1)];
        if (e->host == host) {
            if (e->size == size && memcmp(e->shadow, host, size) == 0) {
                return e->device;
            }
            if (e->size != size) {
                if (small_read_bytes + size > SMALL_READ_MAX_TOTAL_BYTES + e->size) return NULL;
                void *shadow = malloc(size);
                if (!shadow) return NULL;
                free_later(e->device);
                free(e->shadow);
                small_read_bytes += size;
                small_read_bytes -= e->size;
                e->shadow = shadow;
                e->size = size;
                e->device = device_alloc(size);
            }
            memcpy(e->shadow, host, size);
            replay_barrier();
            check(cudaMemcpyAsync(e->device, e->shadow, size,
                cudaMemcpyHostToDevice, 0), "cudaMemcpyAsync H2D");
            device_busy = 1;
            return e->device;
        }
        if (!e->host) {
            if (small_read_bytes + size > SMALL_READ_MAX_TOTAL_BYTES) return NULL;
            void *shadow = malloc(size);
            if (!shadow) return NULL;
            e->host = host;
            e->size = size;
            e->shadow = shadow;
            e->device = device_alloc(size);
            small_read_bytes += size;
            memcpy(shadow, host, size);
            replay_barrier();
            check(cudaMemcpyAsync(e->device, shadow, size,
                cudaMemcpyHostToDevice, 0), "cudaMemcpyAsync H2D");
            device_busy = 1;
            return e->device;
        }
    }
    return NULL;
}

// The memory model of the device (see the comment at the top of this file),
// from LFORTRAN_GPU_MEMORY and what the device reports.
static int choose_memory_model(int device) {
    int integrated = 0, pageable = 0, concurrent = 0;
    if (cudaDeviceGetAttribute(&integrated, cudaDevAttrIntegrated, device)
            != cudaSuccess) {
        integrated = 0;
    }
    if (cudaDeviceGetAttribute(&pageable, cudaDevAttrPageableMemoryAccess,
            device) != cudaSuccess) {
        pageable = 0;
    }
    if (cudaDeviceGetAttribute(&concurrent,
            cudaDevAttrConcurrentManagedAccess, device) != cudaSuccess) {
        concurrent = 0;
    }
    const char *value = getenv("LFORTRAN_GPU_MEMORY");
    int model;
    if (value == NULL || value[0] == '\0' || strcmp(value, "auto") == 0) {
        if (integrated && pageable) {
            model = MEMORY_UNIFIED;
        } else {
#ifdef LFORTRAN_GPU_HIP
            // With XNACK on, managed memory on a separate AMD GPU moves pages
            // on demand, but its speed varied from 5 to 1,380 GB/s between
            // identical runs of a STREAM triad on an MI210; the copy model
            // runs it at about 1 TB/s. With XNACK off a kernel reads the
            // managed pages the host touched from host memory, at 7 GB/s.
            model = MEMORY_COPY;
#else
            model = concurrent ? MEMORY_MANAGED : MEMORY_COPY;
#endif
        }
    } else if (strcmp(value, "copy") == 0) {
        model = MEMORY_COPY;
    } else if (strcmp(value, "unified") == 0) {
        if (!pageable) {
            fprintf(stderr, "LFORTRAN_GPU_MEMORY=unified: the GPU cannot "
                "access host memory (on an AMD GPU, XNACK must be on: "
                "HSA_XNACK=1)\n");
            exit(1);
        }
        model = MEMORY_UNIFIED;
    } else if (strcmp(value, "managed") == 0) {
        model = MEMORY_MANAGED;
    } else {
        fprintf(stderr, "LFORTRAN_GPU_MEMORY=%s is not a memory model "
            "(copy, unified, managed or auto)\n", value);
        exit(1);
    }
    const char *verbose = getenv("LFORTRAN_GPU_VERBOSE");
    if (verbose != NULL && strcmp(verbose, "1") == 0) {
        static const char *names[] = {"copy", "unified", "managed"};
        fprintf(stderr, "lfortran_gpu: %s memory model (the GPU is %s the "
            "host, %s access its pageable memory and %s managed memory "
            "concurrently)\n", names[model],
            integrated ? "integrated with" : "separate from",
            pageable ? "can" : "cannot", concurrent ? "can access" :
            "cannot access");
    }
#ifdef LFORTRAN_GPU_HIP
    // An APU waits by blocking (lfortran_gpu_hip_block_while_waiting).
    if (model == MEMORY_UNIFIED) lfortran_gpu_hip_block_while_waiting();
#endif
    return model;
}

// In the unified memory model a kernel touches host memory through the
// host's page tables, and the first touch of a page by the GPU is a page
// fault that the driver serves: about 2 GB/s on an MI300A, so a kernel
// writing a fresh 512 MB array takes 0.2-0.4 s instead of 0.2 ms. glibc
// serves a large allocation with a fresh mmap and returns it to the system
// when it is freed, so every temporary array a loop allocates again (and the
// accumulators of a reduction) is fresh memory at every launch. Serving every
// allocation from the heap, and not trimming the heap when it shrinks,
// makes freed memory stay mapped, for the host and the GPU, and be reused.
static void keep_freed_memory_mapped(void) {
#ifdef M_MMAP_MAX
    const char *value = getenv("LFORTRAN_GPU_KEEP_MEMORY");
    if (value != NULL && strcmp(value, "0") == 0) return;
    mallopt(M_MMAP_MAX, 0);
    mallopt(M_TRIM_THRESHOLD, -1);
#endif
}

// The memory model, chosen on first use. Without a device it is the copy
// model, and lfortran_gpu_init reports the error.
static int current_memory_model(void) {
    if (memory_model == MEMORY_UNCHOSEN) {
        if (cudaSetDevice(0) != cudaSuccess) {
            return MEMORY_COPY;
        }
        memory_model = choose_memory_model(0);
        unified_memory = memory_model == MEMORY_UNIFIED;
        if (unified_memory) keep_freed_memory_mapped();
    }
    return memory_model;
}

// The allocator of the program (lfortran_allocator_t in
// lfortran_intrinsics.h, which the GPU runtime does not include: a program
// links both).
typedef struct host_allocator {
    void* (*alloc)(void* context, int64_t size);
    void* (*realloc_func)(void* context, void* ptr, int64_t new_size);
    void  (*dealloc)(void* context, void* ptr);
    void* context;
} host_allocator;

// The allocator the managed one replaced, which makes every allocation that
// is not managed.
static host_allocator previous_allocator;

// Managed memory comes from a cache of freed blocks too: cudaMallocManaged
// and cudaFree cost tens of microseconds, and a procedure with an automatic
// array (or one that allocates a temporary) pays them at every call, with the
// device heap rebuilt each time. A block is rounded up to a size class (the
// classes of the device memory cache) and returned to its class when it is
// freed. It goes back to the driver only when its class is full, when the
// cache holds too much, when it is too large to cache, or when the driver is
// out of memory. The recorded size of a block is the size of the whole block.
// A launch that is still pending may use a block when it is freed, so a block
// is handed out again only after the host has waited for the device since (or
// when the device has no work pending): the free does not wait for the device,
// and the host runs ahead of the device through the launches of a procedure
// that allocates temporaries.
typedef struct managed_free_block {
    void *ptr;
    size_t size;
    uint64_t epoch;
} managed_free_block;
enum { MANAGED_POOL_PER_CLASS = 1024 };
static managed_free_block managed_free_blocks[POOL_CLASSES][MANAGED_POOL_PER_CLASS];
static int n_managed_free_blocks[POOL_CLASSES];
static size_t managed_cached_bytes = 0;
static const size_t MANAGED_MAX_BLOCK_BYTES = (size_t)256 << 20;
static const size_t MANAGED_MAX_CACHED_BYTES = (size_t)1024 << 20;

// Gives every cached block back to the driver.
static void managed_cache_flush(void) {
    device_synchronize();
    managed_lock();
    for (int c = 0; c < POOL_CLASSES; c++) {
        for (int i = 0; i < n_managed_free_blocks[c]; i++) {
            (void)cudaFree(managed_free_blocks[c][i].ptr);
        }
        n_managed_free_blocks[c] = 0;
    }
    managed_cached_bytes = 0;
    managed_unlock();
}

// The depth of lfortran_gpu_begin_host_allocations calls not yet ended: the
// allocations made meanwhile are memory of the host. They are the slots of a
// reduction, which the host reads right after every launch: as managed memory
// the host's reads would fault each page over from the device, and the next
// launch's writes fault it back (a dot product of POT3D took 400 microseconds
// instead of 40), while the copy model copies the slots back in one go.
static LFORTRAN_GPU_TLS int host_allocations = 0;

void lfortran_gpu_begin_host_allocations(void) {
    host_allocations++;
}

void lfortran_gpu_end_host_allocations(void) {
    if (host_allocations > 0) host_allocations--;
}

static void* managed_alloc(void *context, int64_t size) {
    if (size >= MANAGED_MIN_BYTES && host_allocations == 0
            && current_memory_model() == MEMORY_MANAGED) {
        size_t block_size = (size_t)size;
        int c = -1;
        if (block_size <= MANAGED_MAX_BLOCK_BYTES) {
            c = pool_class(block_size, &block_size);
            if (c >= POOL_CLASSES) { c = -1; block_size = (size_t)size; }
        }
        void *p = NULL;
        if (c >= 0) {
            managed_lock();
            for (int i = n_managed_free_blocks[c]; i-- > 0;) {
                managed_free_block *b = &managed_free_blocks[c][i];
                if (b->epoch < sync_epoch || !device_busy) {
                    p = b->ptr;
                    *b = managed_free_blocks[c][--n_managed_free_blocks[c]];
                    managed_cached_bytes -= block_size;
                    break;
                }
            }
            managed_unlock();
            if (p) {
                if (managed_record(p, block_size,
                        block_size >= MANAGED_PREFETCH_MIN_BYTES)) return p;
                (void)cudaFree(p);
                p = NULL;
            }
        }
        cudaError_t err = cudaMallocManaged(&p, block_size,
            cudaMemAttachGlobal);
        if (err != cudaSuccess && managed_cached_bytes > 0) {
            managed_cache_flush();
            err = cudaMallocManaged(&p, block_size, cudaMemAttachGlobal);
        }
        if (err == cudaSuccess && p) {
            int large = block_size >= MANAGED_PREFETCH_MIN_BYTES;
            if (!large) prefer_device(p, block_size, 0);
            if (managed_record(p, block_size, large)) return p;
            (void)cudaFree(p);
        }
    }
    void *p = previous_allocator.alloc(context, size);
#ifdef LFORTRAN_GPU_HOST_TRACKING
    track_record_allocation(p, (size_t)size);
#endif
    return p;
}

static void managed_dealloc(void *context, void *ptr) {
#ifdef LFORTRAN_GPU_HOST_TRACKING
    track_forget_allocation(ptr);
#endif
    size_t block_size = managed_forget(ptr);
    if (block_size) {
        size_t unused = 0;
        int c = block_size <= MANAGED_MAX_BLOCK_BYTES
            ? pool_class(block_size, &unused) : -1;
        if (c >= 0 && c < POOL_CLASSES && unused == block_size) {
            int cached = 0;
            managed_lock();
            if (n_managed_free_blocks[c] < MANAGED_POOL_PER_CLASS
                    && managed_cached_bytes + block_size
                        <= MANAGED_MAX_CACHED_BYTES) {
                managed_free_block *b
                    = &managed_free_blocks[c][n_managed_free_blocks[c]++];
                b->ptr = ptr;
                b->size = block_size;
                b->epoch = sync_epoch;
                managed_cached_bytes += block_size;
                cached = 1;
            }
            managed_unlock();
            if (cached) return;
        }
        // A pending launch may still use the memory.
        device_synchronize();
        (void)cudaFree(ptr);
        return;
    }
    previous_allocator.dealloc(context, ptr);
}

static void* managed_realloc(void *context, void *ptr, int64_t size) {
    size_t old = managed_size(ptr);
    if (!old) {
#ifdef LFORTRAN_GPU_HOST_TRACKING
        track_forget_allocation(ptr);
        void *p = previous_allocator.realloc_func(context, ptr, size);
        track_record_allocation(p, (size_t)size);
        return p;
#else
        return previous_allocator.realloc_func(context, ptr, size);
#endif
    }
    void *p = managed_alloc(context, size);
    if (!p) return NULL;
    memcpy(p, ptr, old < (size_t)size ? old : (size_t)size);
    managed_dealloc(context, ptr);
    return p;
}

#if defined(__GNUC__) || defined(_MSC_VER)
// The program's allocator, which a program links from the LFortran runtime
// library; a unit test of this file links none, so it is looked up rather
// than referenced. A Mach-O link does not accept an undefined weak
// reference, so on macOS the dynamic linker finds it. MSVC has no weak
// reference: /alternatename names a function the linker takes instead when
// the program defines none, and the program's reads of a file are not
// filled through the GPU runtime (_lfortran_set_gpu_fill is Linux only).
#if defined(_MSC_VER) && !defined(__GNUC__)
LFORTRAN_GPU_EXTERN_C host_allocator *_lfortran_get_default_allocator(void);
// External: the linker resolves an alternate name among external symbols.
LFORTRAN_GPU_EXTERN_C host_allocator *lfortran_gpu_no_allocator(void) {
    return NULL;
}
#pragma comment(linker, "/alternatename:_lfortran_get_default_allocator" \
    "=lfortran_gpu_no_allocator")
static host_allocator *program_allocator(void) {
    return _lfortran_get_default_allocator();
}
#elif defined(__APPLE__)
#include <dlfcn.h>
static host_allocator *program_allocator(void) {
    void *get = dlsym(RTLD_DEFAULT, "_lfortran_get_default_allocator");
    return get ? ((host_allocator *(*)(void))get)() : NULL;
}
#else
#ifdef __cplusplus
extern "C"
#endif
host_allocator *_lfortran_get_default_allocator(void) __attribute__((weak));
static host_allocator *program_allocator(void) {
    return _lfortran_get_default_allocator
        ? _lfortran_get_default_allocator() : NULL;
}
#endif

// Only a program on Linux reads a file through the stream that calls it, and
// a Mach-O link does not accept an undefined weak reference.
#if defined(__GNUC__) && !defined(__APPLE__)
#define LFORTRAN_GPU_FILL_HOOK 1
#ifdef __cplusplus
extern "C"
#endif
void _lfortran_set_gpu_fill(int64_t (*function)(void *, int64_t,
    int64_t (*)(void *, char *, int64_t, int64_t), void *))
    __attribute__((weak));
#endif

// With host access tracking the LFortran runtime tells the GPU runtime about
// memory it is about to read a file into (track_host_write): a read() or
// ReadFile() into a protected page fails instead of faulting. As for the
// allocator, a unit test of this file links no LFortran runtime.
#if defined(LFORTRAN_GPU_HOST_TRACKING)
#if defined(_MSC_VER) && !defined(__GNUC__)
LFORTRAN_GPU_EXTERN_C void _lfortran_set_gpu_host_write(
    void (*function)(const void *, size_t));
LFORTRAN_GPU_EXTERN_C void lfortran_gpu_no_host_write_hook(
        void (*function)(const void *, size_t)) {
    (void)function;
}
#pragma comment(linker, "/alternatename:_lfortran_set_gpu_host_write" \
    "=lfortran_gpu_no_host_write_hook")
static void install_host_write_hook(void) {
    _lfortran_set_gpu_host_write(track_host_write);
}
#else
#ifdef __cplusplus
extern "C"
#endif
void _lfortran_set_gpu_host_write(void (*function)(const void *, size_t))
    __attribute__((weak));
static void install_host_write_hook(void) {
    if (_lfortran_set_gpu_host_write) {
        _lfortran_set_gpu_host_write(track_host_write);
    }
}
#endif
#endif

LFORTRAN_GPU_CONSTRUCTOR(install_managed_allocator) {
#if defined(LFORTRAN_GPU_HOST_TRACKING)
    install_host_write_hook();
#endif
    host_allocator *a = program_allocator();
    if (!a || a->alloc == managed_alloc) return;
#if defined(LFORTRAN_GPU_FILL_HOOK)
    if (_lfortran_set_gpu_fill) {
        _lfortran_set_gpu_fill(lfortran_gpu_fill_managed);
    }
#endif
    previous_allocator = *a;
    a->alloc = managed_alloc;
    a->realloc_func = managed_realloc;
    a->dealloc = managed_dealloc;
}
#endif

#ifdef LFORTRAN_GPU_HIP
// Before the program, and so before any HIP call (the HIP runtime starts at
// the first one): an APU such as the MI300A can then run in the unified
// model without the user setting HSA_XNACK=1.
__attribute__((constructor)) static void enable_xnack(void) {
    lfortran_gpu_hip_enable_xnack();
}
#endif

#if (defined(__GNUC__) || defined(_MSC_VER)) && !defined(LFORTRAN_GPU_HIP) \
    && !defined(LFORTRAN_CUDA_CPU_EMULATION) && !defined(LFORTRAN_GPU_LAZY_INIT)
// Before the program: the CUDA context of the device is created at the first
// CUDA call, which costs 0.25-0.3 s on an H200. Made lazily, it is the first
// managed allocation or the first launch that pays it, inside the timers of a
// program that times itself (as an nvfortran program that selects its device
// first does not), although the program takes as long either way. It is
// created on the main thread: in a thread started here, cudaSetDevice could
// run before the CUDA runtime was ready and crash. Without a device nothing
// is done, and the first use reports the error. A program linked with
// `--gpu-lazy-init` (LFORTRAN_GPU_LAZY_INIT) leaves the context to the first
// use.
LFORTRAN_GPU_CONSTRUCTOR(create_context_early) {
    if (cudaSetDevice(0) == cudaSuccess) (void)cudaFree(0);
}
#endif

lfortran_gpu_ctx* lfortran_gpu_init(void) {
    static lfortran_gpu_ctx *singleton = NULL;
    if (singleton) return singleton;
    singleton = (lfortran_gpu_ctx*)calloc(1, sizeof(lfortran_gpu_ctx));
    singleton->device_id = 0;
    // Without a device every launch would be skipped and the program would
    // continue with the values its loops never computed.
    check(cudaSetDevice(0), "cudaSetDevice");
    current_memory_model();
    return singleton;
}

void lfortran_gpu_shutdown(lfortran_gpu_ctx* ctx) {
    if (!ctx) return;
    sync_all();
    // The reset frees all device memory, the kept buffers included.
    for (int i = 0; i < n_registered; i++) {
        memset(&kernel_registry[i]->cache, 0, sizeof(slot_cache));
    }
    memset(entries, 0, sizeof(entries));
    n_entries = 0;
    for (int i = 0; i < SMALL_READ_ENTRIES; i++) free(small_reads[i].shadow);
    memset(small_reads, 0, sizeof(small_reads));
    small_read_bytes = 0;
    // The reset frees the managed allocations too.
    managed_lock();
    n_managed = 0;
    managed_unlock();
    cudaDeviceReset();
    free(ctx);
}

lfortran_gpu_kernel* lfortran_gpu_load_kernel(
    lfortran_gpu_ctx* ctx, const char* entry_point, int entry_point_len)
{
    if (!ctx || !entry_point) return NULL;

    char name_buf[LFORTRAN_GPU_MAX_KERNEL_NAME];
    lfortran_gpu_copy_kernel_name(name_buf, entry_point, entry_point_len);

    int entry = -1;
    for (int i = 0; i < n_registered; i++) {
        if (strcmp(kernel_registry[i]->name, name_buf) == 0) {
            entry = i;
            break;
        }
    }
    if (entry < 0) {
        fprintf(stderr, "lfortran_gpu_load_kernel: kernel '%s' not found in registry\n",
            name_buf);
        exit(1);
    }

    lfortran_gpu_kernel *k = (lfortran_gpu_kernel*)calloc(1, sizeof(lfortran_gpu_kernel));
    k->func = kernel_registry[entry]->func;
    k->entry = kernel_registry[entry];
    k->ctx = ctx;
    k->n_args = 0;
    k->cache = &kernel_registry[entry]->cache;
    return k;
}

void lfortran_gpu_release_kernel(lfortran_gpu_kernel* k) {
    if (!k) return;
    for (int i = 0; i < k->n_args; i++) {
        if (k->kind[i] == ARG_SCALAR && k->scalar_args[i].data) {
            free(k->scalar_args[i].data);
        }
    }
    free(k);
}

void lfortran_gpu_set_buffer_arg(lfortran_gpu_kernel* k, int idx,
    void* ptr, size_t size, int access)
{
    if (!k || idx >= MAX_ARGS) return;
    k->buffer_host_ptrs[idx] = ptr;
    k->buffer_sizes[idx] = size;
    k->access[idx] = access;
    k->copied[idx] = 0;
    k->kind[idx] = ARG_BUFFER;
    if (idx >= k->n_args) k->n_args = idx + 1;
}

void lfortran_gpu_set_scratch_arg(lfortran_gpu_kernel* k, int idx,
    size_t size)
{
    if (!k || idx >= MAX_ARGS) return;
    k->buffer_host_ptrs[idx] = NULL;
    k->buffer_sizes[idx] = size;
    k->buffer_device_ptrs[idx] = NULL;
    k->kind[idx] = ARG_SCRATCH;
    if (idx >= k->n_args) k->n_args = idx + 1;
}

void lfortran_gpu_read_scratch_arg(lfortran_gpu_kernel* k, int idx,
    void* dst, size_t size)
{
    if (!k || idx >= MAX_ARGS || size == 0) return;
    if (k->kind[idx] != ARG_SCRATCH || !k->buffer_device_ptrs[idx]
            || size > k->buffer_sizes[idx]) {
        fprintf(stderr, "lfortran_gpu_read_scratch_arg: no scratch buffer "
            "%d of %zu bytes\n", idx, size);
        exit(1);
    }
    sync_all();
    check(cudaMemcpy(dst, k->buffer_device_ptrs[idx], size,
        cudaMemcpyDeviceToHost), "cudaMemcpy D2H");
}

void lfortran_gpu_set_scalar_arg(lfortran_gpu_kernel* k, int idx,
    const void* val, size_t size)
{
    if (!k || idx >= MAX_ARGS) return;
    if (k->scalar_args[idx].data) {
        free(k->scalar_args[idx].data);
    }
    k->scalar_args[idx].data = malloc(size);
    memcpy(k->scalar_args[idx].data, val, size);
    k->scalar_args[idx].size = size;
    k->kind[idx] = ARG_SCALAR;
    if (idx >= k->n_args) k->n_args = idx + 1;
}

/*
Replay of repeated launch sequences as CUDA graphs.

A program that runs the same kernels in the same order again and again (the
layers of a model for every token, the steps of a time loop) launches each
of them with a stream operation, and the device spends time between the
kernels of the stream processing each launch. A graph of the same kernels,
launched once, runs them back to back. So the runtime watches the launches
for a sequence that repeats, and replays the repetitions of it as graphs:

* The launches are numbered, and the runtime keeps the kernel and block size
  of the last REPLAY_HISTORY of them. When a kernel is launched for the third
  time at the same distance P from its last launch, and the P launches
  before the last are the P launches since (the same kernels, with the same
  block sizes, in the same order), the sequence of those P launches is a
  cycle, which the runtime expects to repeat from this launch on. A cycle
  that failed to repeat twice is not expected again; a longer cycle replaces
  a shorter one (the layers of a model repeat within a token, the tokens
  repeat as a whole).
* The launches of an expected cycle are not made: their kernel, grid and
  arguments are recorded, and every `chunk` of them is launched as one
  graph once its last launch is recorded. While the host waits for the
  device at every repetition, the first two launches are made as they come
  and the chunks have 4, 8, ... up to 256 launches, so that the device
  starts on the first ones while the host records the next; once the host
  is ahead of the device (the previous repetition still runs when the next
  is recorded) for two repetitions in a row, the whole cycle is one chunk,
  whose kernels the device runs back to back. A chunk has two graphs, which
  the repetitions use in turn: the first two capture them on a stream of
  their own and instantiate them, and later ones set the grid and the
  arguments of each kernel node that differ from what the graph holds
  (cudaGraphExecKernelNodeSetParams), while the other graph may still be
  pending, and launch it. The graphs run on the default stream, as every
  launch and copy of this runtime, and keep the overlap of consecutive
  kernels (--gpu-overlap) as programmatic edges. On an H200, a decode step
  of Qwen3.8-27B (452 launches, the host ahead) went from 8.86 to 8.82 ms.
* A launch that is not the expected one makes the recorded launches of the
  chunk (none of which has run) and itself be launched as usual, and ends
  the cycle.
* Anything else the runtime does on the device -- a copy, a free, a
  wait -- first launches the recorded launches as usual
  (replay_barrier): it must come after them, as it would have. The rest of
  the chunk is then launched as usual too; a chunk that a barrier interrupts
  twice is never recorded again, and a cycle in one chunk goes back to
  chunks for good. A prefetch or a fill of managed memory no launch has
  used yet needs no barrier. What the host does in memory a kernel uses
  it does after a wait or a sync (gpu_launch_sync.cpp), which is such a
  barrier, so a recorded launch sees the memory as it would have.

LFORTRAN_GPU_GRAPHS=0 turns the replay off.
*/

// Whether launches overlap the end of the kernel before them (--gpu-overlap
// on an sm_90 or newer device).
static int replay_overlap = 0;

static void issue_launch(kernel_func_t func, dim3 grid, dim3 block,
        void **args, cudaStream_t stream) {
#ifdef LFORTRAN_GPU_OVERLAP
    if (replay_overlap) {
        cudaLaunchConfig_t cfg;
        memset(&cfg, 0, sizeof(cfg));
        cfg.gridDim = grid;
        cfg.blockDim = block;
        cfg.stream = stream;
        cudaLaunchAttribute attr[1];
        attr[0].id = cudaLaunchAttributeProgrammaticStreamSerialization;
        attr[0].val.programmaticStreamSerializationAllowed = 1;
        cfg.attrs = attr;
        cfg.numAttrs = 1;
        check(cudaLaunchKernelExC(&cfg, (const void*)func, args),
            "cudaLaunchKernelExC");
        device_busy = 1;
        return;
    }
#endif
    check(cudaLaunchKernel((const void*)func, grid, block, args, 0, stream),
        "cudaLaunchKernel");
    device_busy = 1;
}

#if !defined(LFORTRAN_CUDA_CPU_EMULATION) && !defined(LFORTRAN_GPU_HIP)

enum {
    REPLAY_HISTORY = 1 << 14,
    REPLAY_MIN_PERIOD = 4,
    REPLAY_MAX_PERIOD = 4096,
    REPLAY_CHUNK_MAX = 256,
    REPLAY_FAILED = 8,
    // Repetitions in a row with the host ahead (behind) before the cycle is
    // launched as one graph (in chunks again).
    REPLAY_SWITCH = 2,
};

// A launch: the kernel, its grid and block, and the values of its
// arguments, one after another.
typedef struct replay_launch {
    kernel_func_t func;
    dim3 grid, block;
    int n_args;
    size_t sizes[MAX_ARGS];
    unsigned char *bytes;
    size_t capacity;
} replay_launch;

// A chunk of the cycle, launched as one graph. It has two, used by the
// repetitions in turn, so that the arguments of one can be set while the
// other is still pending.
typedef struct replay_chunk {
    int start, end;
    cudaGraph_t graph[2];
    cudaGraphExec_t exec[2];
    // Launch as usual: the first launches of the cycle, a chunk that
    // barriers interrupt, or one whose graph could not be made.
    int direct;
    int interrupted;
} replay_chunk;

typedef struct replay_kernel {
    kernel_func_t func;
    // The two last launches of the kernel, plus one (0: none).
    long long last[2];
    // The periods at which a cycle starting at the kernel failed to repeat,
    // and how often.
    int failed_period[REPLAY_FAILED];
    int failed_count[REPLAY_FAILED];
} replay_kernel;

static int replay_enabled = -1;
static long long replay_launches = 0;
static kernel_func_t replay_history_func[REPLAY_HISTORY];
static dim3 replay_history_block[REPLAY_HISTORY];
// The cycle expected: its period (0: none), the kernel it starts at (an
// index into replay_kernels, which grows), the position of the next launch
// in it, the launches recorded (`pending`), and, for each of the two graphs
// of a chunk, the arguments it holds (`applied`) and its nodes.
static int replay_period = 0;
static int replay_start = 0;
static int replay_pos = 0;
static kernel_func_t *replay_expected_func = NULL;
static dim3 *replay_expected_block = NULL;
static replay_launch *replay_pending = NULL;
static replay_launch *replay_applied[2] = {NULL, NULL};
static cudaGraphNode_t *replay_nodes[2] = {NULL, NULL};
static size_t replay_records = 0;
static replay_chunk *replay_chunks = NULL;
static int replay_n_chunks = 0;
// The repetition being recorded, counted from the start of the cycle.
static long long replay_iteration = 0;
// The chunk of the next launch, and whether its launches are made as usual
// in this repetition (a barrier interrupted it).
static int replay_chunk_at = 0;
static int replay_chunk_direct = 0;
// Whether the cycle is one chunk, and how many repetitions in a row found
// the host ahead of the device, or behind it: the previous repetition still
// running (replay_done) when this one is recorded, or done.
static int replay_whole = 0;
static int replay_ahead = 0, replay_behind = 0;
// Whether a barrier interrupted the cycle as one chunk: it is launched in
// chunks from the end of that repetition on.
static int replay_whole_interrupted = 0;
static cudaEvent_t replay_done[2] = {NULL, NULL};
static cudaStream_t replay_capture_stream = NULL;
static replay_kernel *replay_kernels = NULL;
static int replay_n_kernels = 0;

static void *replay_alloc(void *p, size_t size) {
    void *grown = realloc(p, size);
    if (!grown) {
        fprintf(stderr, "lfortran_gpu: out of memory\n");
        exit(1);
    }
    return grown;
}

static void replay_store(replay_launch *r, kernel_func_t func, dim3 grid,
        dim3 block, int n_args, void **args, const size_t *sizes) {
    size_t total = 0;
    for (int i = 0; i < n_args; i++) total += sizes[i];
    if (r->capacity < total) {
        r->bytes = (unsigned char *)replay_alloc(r->bytes, total);
        r->capacity = total;
    }
    size_t at = 0;
    for (int i = 0; i < n_args; i++) {
        memcpy(r->bytes + at, args[i], sizes[i]);
        r->sizes[i] = sizes[i];
        at += sizes[i];
    }
    r->func = func;
    r->grid = grid;
    r->block = block;
    r->n_args = n_args;
}

// The pointers to the values of the arguments of `r`.
static void replay_arg_pointers(const replay_launch *r, void **args) {
    size_t at = 0;
    for (int i = 0; i < r->n_args; i++) {
        args[i] = r->bytes + at;
        at += r->sizes[i];
    }
}

static void replay_copy(replay_launch *to, const replay_launch *from) {
    void *args[MAX_ARGS];
    replay_arg_pointers(from, args);
    replay_store(to, from->func, from->grid, from->block, from->n_args, args,
        from->sizes);
}

static int replay_same(const replay_launch *a, const replay_launch *b) {
    if (a->func != b->func || a->n_args != b->n_args
            || a->grid.x != b->grid.x || a->grid.y != b->grid.y
            || a->grid.z != b->grid.z) {
        return 0;
    }
    size_t total = 0;
    for (int i = 0; i < a->n_args; i++) {
        if (a->sizes[i] != b->sizes[i]) return 0;
        total += a->sizes[i];
    }
    return memcmp(a->bytes, b->bytes, total) == 0;
}

static void replay_issue(const replay_launch *r) {
    void *args[MAX_ARGS];
    replay_arg_pointers(r, args);
    issue_launch(r->func, r->grid, r->block, args, 0);
}

// Launches the recorded launches of the chunk being recorded as usual.
static void replay_flush(void) {
    if (replay_period == 0 || replay_chunk_direct) return;
    replay_chunk *c = &replay_chunks[replay_chunk_at];
    for (int p = c->start; p < replay_pos; p++) {
        replay_issue(&replay_pending[p]);
    }
}

static void replay_destroy_chunks(void) {
    for (int c = 0; c < replay_n_chunks; c++) {
        for (int g = 0; g < 2; g++) {
            // A graph still running is freed when it is done.
            if (replay_chunks[c].exec[g]) {
                cudaGraphExecDestroy(replay_chunks[c].exec[g]);
            }
            if (replay_chunks[c].graph[g]) {
                cudaGraphDestroy(replay_chunks[c].graph[g]);
            }
        }
    }
    replay_n_chunks = 0;
}

static void replay_end_cycle(void) {
    replay_flush();
    replay_destroy_chunks();
    replay_period = 0;
}

static void replay_barrier(void) {
    if (replay_period == 0 || replay_chunk_direct) return;
    replay_chunk *c = &replay_chunks[replay_chunk_at];
    if (replay_pos == c->start) return;
    replay_flush();
    replay_chunk_direct = 1;
    // A cycle in one chunk goes back to chunks at the end of the
    // repetition, for good; a chunk interrupted twice is launched as usual.
    if (replay_whole) {
        replay_whole_interrupted = 1;
    } else if (++c->interrupted >= 2) {
        c->direct = 1;
    }
}

static replay_kernel *replay_kernel_of(kernel_func_t func) {
    for (int i = 0; i < replay_n_kernels; i++) {
        if (replay_kernels[i].func == func) return &replay_kernels[i];
    }
    replay_kernels = (replay_kernel *)replay_alloc(replay_kernels,
        (replay_n_kernels + 1) * sizeof(replay_kernel));
    replay_kernel *r = &replay_kernels[replay_n_kernels++];
    memset(r, 0, sizeof(*r));
    r->func = func;
    return r;
}

static int replay_failures(replay_kernel *r, int period) {
    for (int i = 0; i < REPLAY_FAILED; i++) {
        if (r->failed_period[i] == period) return r->failed_count[i];
    }
    return 0;
}

static void replay_fail(replay_kernel *r, int period) {
    int slot = 0;
    for (int i = 0; i < REPLAY_FAILED; i++) {
        if (r->failed_period[i] == period) {
            r->failed_count[i]++;
            return;
        }
        if (r->failed_count[i] < r->failed_count[slot]) slot = i;
    }
    r->failed_period[slot] = period;
    r->failed_count[slot] = 1;
}

static int same_dim(dim3 a, dim3 b) {
    return a.x == b.x && a.y == b.y && a.z == b.z;
}

// The period of a cycle that starts at this launch, the launch `i` of the
// kernel `r`, or 0.
static int replay_cycle_at(replay_kernel *r, long long i) {
    if (r->last[0] == 0 || r->last[1] == 0) return 0;
    long long j = r->last[0] - 1, j2 = r->last[1] - 1;
    long long period = i - j;
    if (j - j2 != period || period < REPLAY_MIN_PERIOD
            || period > REPLAY_MAX_PERIOD || i - j2 > REPLAY_HISTORY
            || period <= replay_period
            || replay_failures(r, (int)period) >= 2) {
        return 0;
    }
    for (long long q = 0; q < period; q++) {
        long long a = (j2 + q) % REPLAY_HISTORY, b = (j + q) % REPLAY_HISTORY;
        if (replay_history_func[a] != replay_history_func[b]
                || !same_dim(replay_history_block[a],
                    replay_history_block[b])) {
            return 0;
        }
    }
    return (int)period;
}

// Splits the cycle into chunks: one, or, while the device may be waiting
// for the host, the first two launches made as usual and then chunks of 4,
// 8, ... up to REPLAY_CHUNK_MAX, so that the device starts on the first
// launches while the host records the next.
static void replay_plan(int whole) {
    replay_destroy_chunks();
    replay_chunks = (replay_chunk *)replay_alloc(replay_chunks,
        (size_t)replay_period * sizeof(replay_chunk));
    for (int start = 0, size = whole ? replay_period : 2;
            start < replay_period;) {
        replay_chunk *c = &replay_chunks[replay_n_chunks++];
        memset(c, 0, sizeof(*c));
        c->start = start;
        c->end = start + size < replay_period ? start + size : replay_period;
        c->direct = !whole && start == 0;
        start = c->end;
        if (size < REPLAY_CHUNK_MAX) size *= 2;
    }
    replay_whole = whole;
    replay_ahead = replay_behind = 0;
}

// Expects the cycle of `period` launches before launch `i` to repeat from
// launch `i` on.
static void replay_begin_cycle(replay_kernel *r, long long i, int period) {
    replay_end_cycle();
    size_t n = (size_t)period;
    replay_expected_func = (kernel_func_t *)replay_alloc(replay_expected_func,
        n * sizeof(kernel_func_t));
    replay_expected_block = (dim3 *)replay_alloc(replay_expected_block,
        n * sizeof(dim3));
    // The launch records keep their storage from one cycle to the next.
    if (replay_records < n) {
        replay_pending = (replay_launch *)replay_alloc(replay_pending,
            n * sizeof(replay_launch));
        memset(replay_pending + replay_records, 0,
            (n - replay_records) * sizeof(replay_launch));
        for (int g = 0; g < 2; g++) {
            replay_applied[g] = (replay_launch *)replay_alloc(
                replay_applied[g], n * sizeof(replay_launch));
            memset(replay_applied[g] + replay_records, 0,
                (n - replay_records) * sizeof(replay_launch));
            replay_nodes[g] = (cudaGraphNode_t *)replay_alloc(
                replay_nodes[g], n * sizeof(cudaGraphNode_t));
        }
        replay_records = n;
    }
    for (int q = 0; q < period; q++) {
        long long a = (i - period + q) % REPLAY_HISTORY;
        replay_expected_func[q] = replay_history_func[a];
        replay_expected_block[q] = replay_history_block[a];
    }
    replay_period = period;
    replay_plan(0);
    replay_whole_interrupted = 0;
    replay_start = (int)(r - replay_kernels);
    replay_pos = 0;
    replay_iteration = 0;
    replay_chunk_at = 0;
    replay_chunk_direct = replay_chunks[0].direct;
}

// The node of the kernel launched last on the capturing stream.
static cudaGraphNode_t replay_captured_node(cudaStream_t stream) {
    enum cudaStreamCaptureStatus status;
    const cudaGraphNode_t *deps = NULL;
    size_t n_deps = 0;
#if CUDART_VERSION >= 13000
    if (cudaStreamGetCaptureInfo(stream, &status, NULL, NULL, &deps, NULL,
            &n_deps) != cudaSuccess || n_deps != 1) {
        return NULL;
    }
#else
    if (cudaStreamGetCaptureInfo(stream, &status, NULL, NULL, &deps,
            &n_deps) != cudaSuccess || n_deps != 1) {
        return NULL;
    }
#endif
    return deps[0];
}

// Graph `g` of chunk `c`, captured from its recorded launches. Whether it
// could be made.
static int replay_capture(replay_chunk *c, int g) {
    if (!replay_capture_stream && cudaStreamCreateWithFlags(
            &replay_capture_stream, cudaStreamNonBlocking) != cudaSuccess) {
        return 0;
    }
    if (cudaStreamBeginCapture(replay_capture_stream,
            cudaStreamCaptureModeThreadLocal) != cudaSuccess) {
        return 0;
    }
    int ok = 1;
    for (int p = c->start; p < c->end && ok; p++) {
        void *args[MAX_ARGS];
        replay_arg_pointers(&replay_pending[p], args);
        issue_launch(replay_pending[p].func, replay_pending[p].grid,
            replay_pending[p].block, args, replay_capture_stream);
        replay_nodes[g][p] = replay_captured_node(replay_capture_stream);
        if (!replay_nodes[g][p]) ok = 0;
    }
    cudaGraph_t graph = NULL;
    if (cudaStreamEndCapture(replay_capture_stream, &graph) != cudaSuccess) {
        ok = 0;
    }
    if (ok && cudaGraphInstantiate(&c->exec[g], graph, 0) != cudaSuccess) {
        c->exec[g] = NULL;
        ok = 0;
    }
    if (!ok) {
        (void)cudaGetLastError();
        if (graph) cudaGraphDestroy(graph);
        return 0;
    }
    c->graph[g] = graph;
    for (int p = c->start; p < c->end; p++) {
        replay_copy(&replay_applied[g][p], &replay_pending[p]);
    }
    return 1;
}

// Launches chunk `c`, whose launches are all recorded, as a graph.
static void replay_run_chunk(replay_chunk *c) {
    int g = (int)(replay_iteration & 1);
    if (!c->exec[g] && !replay_capture(c, g)) {
        c->direct = 1;
        for (int p = c->start; p < c->end; p++) {
            replay_issue(&replay_pending[p]);
        }
        return;
    }
    for (int p = c->start; p < c->end; p++) {
        replay_launch *r = &replay_pending[p];
        if (replay_same(r, &replay_applied[g][p])) continue;
        void *args[MAX_ARGS];
        replay_arg_pointers(r, args);
        struct cudaKernelNodeParams params;
        memset(&params, 0, sizeof(params));
        params.func = (void *)r->func;
        params.gridDim = r->grid;
        params.blockDim = r->block;
        params.kernelParams = args;
        check(cudaGraphExecKernelNodeSetParams(c->exec[g],
            replay_nodes[g][p], &params),
            "cudaGraphExecKernelNodeSetParams");
        replay_copy(&replay_applied[g][p], r);
    }
    check(cudaGraphLaunch(c->exec[g], 0), "cudaGraphLaunch");
    device_busy = 1;
}

// At the end of a repetition: launches its graphs in one chunk from now on
// when the host has been ahead of the device (the previous repetition
// still running) for REPLAY_SWITCH repetitions in a row, in chunks again
// when it has been behind as long.
static void replay_end_repetition(void) {
    int g = (int)(replay_iteration & 1);
    if (!replay_done[g] && cudaEventCreateWithFlags(&replay_done[g],
            cudaEventDisableTiming) != cudaSuccess) {
        replay_done[g] = NULL;
        return;
    }
    if (replay_iteration > 0 && replay_done[1 - g]) {
        if (cudaEventQuery(replay_done[1 - g]) == cudaErrorNotReady) {
            replay_ahead++;
            replay_behind = 0;
        } else {
            (void)cudaGetLastError();
            replay_behind++;
            replay_ahead = 0;
        }
    }
    check(cudaEventRecord(replay_done[g], 0), "cudaEventRecord");
    if (!replay_whole && !replay_whole_interrupted
            && replay_ahead >= REPLAY_SWITCH) {
        replay_plan(1);
    } else if (replay_whole && (replay_whole_interrupted
            || replay_behind >= REPLAY_SWITCH)) {
        replay_plan(0);
    }
}

// Makes the launch of `func`, or records it as one of the cycle expected.
static void replay_launch_or_issue(kernel_func_t func, dim3 grid, dim3 block,
        int n_args, void **args, const size_t *sizes) {
    if (replay_enabled < 0) {
        const char *value = getenv("LFORTRAN_GPU_GRAPHS");
        replay_enabled = !(value && value[0] == '0');
    }
    if (!replay_enabled) {
        issue_launch(func, grid, block, args, 0);
        return;
    }
    long long i = replay_launches++;
    replay_history_func[i % REPLAY_HISTORY] = func;
    replay_history_block[i % REPLAY_HISTORY] = block;
    replay_kernel *r = replay_kernel_of(func);
    int period = replay_cycle_at(r, i);
    if (period) {
        replay_begin_cycle(r, i, period);
    } else if (replay_period && (func != replay_expected_func[replay_pos]
            || !same_dim(block, replay_expected_block[replay_pos]))) {
        replay_fail(&replay_kernels[replay_start], replay_period);
        replay_end_cycle();
    }
    r->last[1] = r->last[0];
    r->last[0] = i + 1;
    if (replay_period == 0 || replay_chunk_direct) {
        issue_launch(func, grid, block, args, 0);
    } else {
        replay_store(&replay_pending[replay_pos], func, grid, block, n_args,
            args, sizes);
        device_busy = 1;
    }
    if (replay_period == 0) return;
    replay_pos++;
    replay_chunk *c = &replay_chunks[replay_chunk_at];
    if (replay_pos < c->end) return;
    if (!replay_chunk_direct) replay_run_chunk(c);
    replay_chunk_at++;
    if (replay_pos == replay_period) {
        replay_end_repetition();
        replay_iteration++;
        replay_pos = 0;
        replay_chunk_at = 0;
    }
    replay_chunk_direct = replay_chunks[replay_chunk_at].direct;
}

#else
// The CPU emulation and HIP make every launch as it comes.
static void replay_barrier(void) {}

static void replay_launch_or_issue(kernel_func_t func, dim3 grid, dim3 block,
        int n_args, void **args, const size_t *sizes) {
    (void)n_args;
    (void)sizes;
    (void)replay_overlap;
    issue_launch(func, grid, block, args, 0);
}
#endif

#if !defined(LFORTRAN_CUDA_CPU_EMULATION) && !defined(LFORTRAN_GPU_HIP)
static int multiprocessor_count(void) {
    static int count = -1;
    if (count < 0) {
        int device = 0;
        if (cudaGetDevice(&device) != cudaSuccess
                || cudaDeviceGetAttribute(&count,
                    cudaDevAttrMultiProcessorCount, device) != cudaSuccess) {
            count = 0;
        }
    }
    return count;
}
#endif

// The version of the kernel of `k` a launch of `blocks` blocks of
// `threads` threads runs. The blocks of a launch run in waves: as many at a
// time as share a multiprocessor, times the multiprocessors. The blocks of
// a wave share the memory bandwidth of their multiprocessor, so a wave of
// n blocks each takes about n times as long as a wave of one, and the last
// wave as long as a full one: the launch takes about ceil(waves) * n. A
// version that lets more blocks share a multiprocessor pays when it saves
// a wave. The more blocks a multiprocessor holds, the more loads they keep
// in flight, which pays for a few more blocks in the waves: the version
// with more blocks is taken up to 1/64 more. On an H200 (132
// multiprocessors), a q8 matrix-vector product of 4120 blocks takes 3
// waves of 14 or 2 of 16 (42 against 32: 27.1 us against 26.1), one of
// 8704 blocks 5 of either (70 against 80: 52.0 us against 52.4), one of
// 62,080 blocks 34 or 30 (476 against 480: 325 us against 318). The
// kernel itself when it has one version, or when the device does not tell
// its occupancy.
static kernel_func_t launch_version(lfortran_gpu_kernel *k,
        long long blocks, int threads) {
    kernel_entry *e = k->entry;
    if (e == NULL || e->variant == NULL) return k->func;
#if defined(LFORTRAN_CUDA_CPU_EMULATION) || defined(LFORTRAN_GPU_HIP)
    (void)blocks;
    (void)threads;
    return k->func;
#else
    if (e->occupancy_threads != threads) {
        e->occupancy_threads = threads;
        kernel_func_t versions[2] = {e->func, e->variant};
        for (int v = 0; v < 2; v++) {
            int n = 0;
            if (cudaOccupancyMaxActiveBlocksPerMultiprocessor(&n,
                    (const void*)versions[v], threads, 0) != cudaSuccess) {
                (void)cudaGetLastError();
                n = 0;
            }
            e->occupancy[v] = n;
        }
    }
    int multiprocessors = multiprocessor_count();
    if (multiprocessors <= 0 || e->occupancy[0] <= 0
            || e->occupancy[1] <= 0) {
        return k->func;
    }
    long long cost[2];
    for (int v = 0; v < 2; v++) {
        long long wave = (long long)e->occupancy[v] * multiprocessors;
        cost[v] = (blocks + wave - 1) / wave * e->occupancy[v];
    }
    return cost[1] * 64 <= cost[0] * 65 ? e->variant : k->func;
#endif
}

void lfortran_gpu_launch(lfortran_gpu_ctx* ctx, lfortran_gpu_kernel* k,
    int grid[3], int block[3])
{
    lfortran_gpu_validate_launch(grid, block);
    if (!ctx || !k) return;

    int is_buffer[MAX_ARGS];
    for (int i = 0; i < k->n_args; i++) {
        is_buffer[i] = k->kind[i] == ARG_BUFFER;
    }
    // Same-address writable aliases need one covering size for this launch,
    // not alternating sizes of the same dirty resident. Nonempty reads within
    // that range must use its shared binding too. Keep the original byte counts.
    size_t resident_sizes[MAX_ARGS] = {0};
    for (int i = 0; i < k->n_args; i++) {
        if (k->kind[i] != ARG_BUFFER || k->buffer_sizes[i] == 0) continue;
        resident_sizes[i] = k->buffer_sizes[i];
        for (int j = 0; j < k->n_args; j++) {
            if (k->kind[j] == ARG_BUFFER && k->access[j] != LFORTRAN_GPU_READ
                    && k->buffer_host_ptrs[j] == k->buffer_host_ptrs[i]
                    && k->buffer_sizes[j] > resident_sizes[i]) {
                resident_sizes[i] = k->buffer_sizes[j];
            }
        }
    }
    for (int i = 0; i < k->n_args; i++) {
        if (k->kind[i] == ARG_BUFFER
                && overlaps_dirty(k->buffer_host_ptrs[i],
                    resident_sizes[i])) {
            sync_all();
            break;
        }
    }
    // Preparing any argument may sync to retire allocations or evict residents.
    // That clears dirty flags and can invalidate earlier bindings: prepare them
    // again before dispatch, as in the Metal runtime.
    uint64_t syncs;
    // Whether the kernel reads host memory in place, which the host does
    // not change before lfortran_gpu_wait.
    int reads_in_place;
    do {
        syncs = n_syncs;
        reads_in_place = 0;
        // Writable ranges first, so a read of the same range uses their memory.
        for (int i = 0; i < k->n_args; i++) {
            if (k->kind[i] != ARG_BUFFER || k->access[i] == LFORTRAN_GPU_READ)
                continue;
            if (managed_contains(k->buffer_host_ptrs[i], resident_sizes[i])) {
                managed_to_device(k->buffer_host_ptrs[i], resident_sizes[i]);
                k->buffer_device_ptrs[i] = k->buffer_host_ptrs[i];
                continue;
            }
            int discard = k->access[i] == LFORTRAN_GPU_WRITE_DISCARD
                && lfortran_gpu_discard_allowed(i, k->buffer_host_ptrs,
                    k->buffer_sizes, is_buffer, k->n_args);
            k->buffer_device_ptrs[i] = k->buffer_sizes[i] == 0 ? NULL
                : resident_for_write(k->buffer_host_ptrs[i], resident_sizes[i],
                    discard);
        }
        for (int i = 0; i < k->n_args; i++) {
            if (k->kind[i] != ARG_BUFFER || k->access[i] != LFORTRAN_GPU_READ)
                continue;
            size_t size = k->buffer_sizes[i];
            void *host = k->buffer_host_ptrs[i];
            void *d_ptr = NULL;
            if (size > 0 && managed_contains(host, size)) {
                managed_to_device(host, size);
                d_ptr = host;
                reads_in_place = 1;
            } else if (size > 0) {
                d_ptr = dirty_resident(host, resident_sizes[i]);
                if (!d_ptr && unified_memory
                        && size > UNIFIED_COPY_MAX_BYTES) {
                    d_ptr = use_in_place(entry_for(host, size));
                    reads_in_place = 1;
                } else if (!d_ptr && !unified_memory
                        && size >= KEEP_READ_MIN_BYTES) {
                    d_ptr = kept_read(host, size);
                } else if (!d_ptr && !unified_memory) {
                    d_ptr = small_read(host, size);
                }
                if (d_ptr) {
                    k->copied[i] = 0;
                } else {
                    // The chunks of a launch hand the buffer over once: the
                    // copy the first one made is still there, unless the
                    // memory was replaced or another handle filled it.
                    void *previous = k->cache->buffers[i];
                    d_ptr = slot_buffer(k->cache, i, size);
                    if (!k->copied[i] || d_ptr != previous
                            || k->cache->filled_by[i] != k) {
                        replay_barrier();
                        check(cudaMemcpyAsync(d_ptr, host, size,
                            cudaMemcpyHostToDevice, 0),
                            "cudaMemcpyAsync H2D");
        device_busy = 1;
                        k->copied[i] = 1;
                        k->cache->filled_by[i] = k;
                    }
                }
            }
            k->buffer_device_ptrs[i] = d_ptr;
        }
        for (int i = 0; i < k->n_args; i++) {
            if (k->kind[i] != ARG_SCRATCH) continue;
            void *previous = k->cache->buffers[i];
            k->buffer_device_ptrs[i] = k->buffer_sizes[i] == 0 ? NULL
                : slot_buffer(k->cache, i, k->buffer_sizes[i]);
            k->cache->filled_by[i] = NULL;
            if (k->buffer_device_ptrs[i] != NULL
                    && k->buffer_device_ptrs[i] != previous) {
                check(cudaMemsetAsync(k->buffer_device_ptrs[i], 0,
                    k->cache->capacities[i], 0), "cudaMemsetAsync");
                device_busy = 1;
            }
        }
    } while (syncs != n_syncs);

#ifdef LFORTRAN_CUDA_CPU_EMULATION
    // In the CPU emulation, a range the kernel discards holds garbage (0xff
    // bytes) at every launch, not only in fresh device memory: whatever an
    // earlier launch left in a reused buffer must not let a kernel that reads
    // the range before writing all of it pass. A device keeps the old bytes.
    // In the unified memory model the range is host memory, which the
    // emulated stream, running everything when it is issued, lets the host
    // fill itself.
    for (int i = 0; i < k->n_args; i++) {
        if (k->kind[i] == ARG_BUFFER && k->buffer_sizes[i] > 0
                && k->access[i] == LFORTRAN_GPU_WRITE_DISCARD
                && lfortran_gpu_discard_allowed(i, k->buffer_host_ptrs,
                    k->buffer_sizes, is_buffer, k->n_args)) {
            if (unified_memory) {
                memset(k->buffer_device_ptrs[i], 0xff, k->buffer_sizes[i]);
            } else {
                check(cudaMemsetAsync(k->buffer_device_ptrs[i], 0xff,
                    k->buffer_sizes[i], 0), "cudaMemsetAsync");
                device_busy = 1;
            }
        }
    }
#endif

    // Build the kernel argument array for cudaLaunchKernel: a device
    // pointer for a buffer, the value for a scalar.
    void *args[MAX_ARGS];
    size_t sizes[MAX_ARGS];
    int arg_idx = 0;
    for (int i = 0; i < k->n_args; i++) {
        if (k->kind[i] == ARG_SCALAR) {
            sizes[arg_idx] = k->scalar_args[i].size;
            args[arg_idx++] = k->scalar_args[i].data;
        } else {
            sizes[arg_idx] = sizeof(void *);
            args[arg_idx++] = &k->buffer_device_ptrs[i];
        }
    }

    dim3 grid_dim = {(unsigned)grid[0], (unsigned)grid[1], (unsigned)grid[2]};
    dim3 block_dim = {(unsigned)block[0], (unsigned)block[1],
        (unsigned)block[2]};
    kernel_func_t func = launch_version(k,
        (long long)grid[0] * grid[1] * grid[2], block[0] * block[1] * block[2]);
#ifdef LFORTRAN_GPU_OVERLAP
    // --gpu-overlap: the kernels begin with griddepcontrol.wait, so the
    // launch may overlap the end of the previous kernel of the stream. On a
    // device older than sm_90 the kernels have no wait: launch as usual.
    static int overlap = -1;
    if (overlap < 0) {
        int dev = 0, major = 0;
        overlap = cudaGetDevice(&dev) == cudaSuccess
            && cudaDeviceGetAttribute(&major,
                cudaDevAttrComputeCapabilityMajor, dev) == cudaSuccess
            && major >= 9;
    }
    replay_overlap = overlap;
#endif
    replay_launch_or_issue(func, grid_dim, block_dim, arg_idx, args,
        sizes);
    if (reads_in_place) pending_in_place_reads = 1;
}

void lfortran_gpu_sync(lfortran_gpu_ctx* ctx) {
    if (!ctx) return;
    // With host access tracking, what the host does not touch stays on the
    // device (TRACK_LAZY).
    sync_mode(1);
}

void lfortran_gpu_wait(lfortran_gpu_ctx* ctx) {
    if (!ctx) return;
    replay_barrier();
    end_wait_period();
    if (!pending_in_place_reads) return;
    pending_in_place_reads = 0;
    device_synchronize();
}

void lfortran_gpu_keep(lfortran_gpu_ctx* ctx, void* ptr, size_t size) {
    if (!ctx || !ptr || size == 0) return;
    const char *lo = (const char *)ptr, *hi = lo + size;
    for (int i = 0; i < n_entries; i++) {
        resident *e = &entries[i];
        const char *h = (const char *)e->host;
        if (e->used && e->fresh && !e->dirty && h >= lo
                && h + e->size <= hi) {
            e->keep = 1;
        }
    }
}

void lfortran_gpu_discard(lfortran_gpu_ctx* ctx, void* ptr, size_t size) {
    if (!ctx || size == 0) return;
    // In the unified memory model a pending launch may still write the host
    // memory that is about to be freed.
    for (int i = 0; unified_memory && i < n_entries; i++) {
        if (entries[i].used && entries[i].dirty && entries[i].in_place
                && overlaps(entries[i].host, entries[i].size, ptr, size)) {
            sync_all();
            break;
        }
    }
    // A pending launch may read the memory in place too.
    int read_in_place = 0;
    for (int i = 0; i < n_entries && pending_in_place_reads; i++) {
        if (entries[i].used && entries[i].in_place
                && overlaps(entries[i].host, entries[i].size, ptr, size)) {
            read_in_place = 1;
        }
    }
    if (read_in_place) lfortran_gpu_wait(ctx);
    for (int i = 0; i < n_entries; i++) {
        if (entries[i].used
                && overlaps(entries[i].host, entries[i].size, ptr, size)) {
            remove_entry(i);
        }
    }
}

long long lfortran_gpu_cache_bytes(void) {
    static long long bytes = -1;
    if (bytes < 0) {
        int device = 0, size = 0;
        if (cudaGetDevice(&device) != cudaSuccess
                || cudaDeviceGetAttribute(&size, cudaDevAttrL2CacheSize,
                    device) != cudaSuccess) {
            size = 0;
        }
        bytes = size;
#ifdef LFORTRAN_GPU_HIP
        bytes = lfortran_gpu_hip_last_level_cache(device, bytes);
#endif
    }
    return bytes;
}

long long lfortran_gpu_heap_size(void) {
    return lfortran_gpu_parse_heap_size();
}

void lfortran_gpu_metal_telemetry_snapshot(lfortran_gpu_ctx* ctx,
    lfortran_gpu_metal_telemetry *out)
{
    (void)ctx;
    if (!out) return;
    memset(out, 0, sizeof(*out));
}

void lfortran_gpu_metal_telemetry_snapshot_sync(lfortran_gpu_ctx* ctx,
    lfortran_gpu_metal_telemetry *out)
{
    if (ctx) lfortran_gpu_sync(ctx);
    lfortran_gpu_metal_telemetry_snapshot(ctx, out);
}
