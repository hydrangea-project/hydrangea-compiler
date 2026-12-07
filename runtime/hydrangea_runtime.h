#ifndef HYDRANGEA_RUNTIME_H
#define HYDRANGEA_RUNTIME_H

/* clock_gettime under -std=c99. */
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 199309L
#endif

#include <stdint.h>
#include <stdlib.h>
#include <stdio.h>
#include <stdarg.h>
#include <string.h>
#include <math.h>
#include <sys/mman.h>

#ifdef __cplusplus
#include <atomic>
#define HYD_ATOMIC_INT64 std::atomic<int64_t>
#else
#define HYD_ATOMIC_INT64 _Atomic int64_t
#endif

#include "simde/x86/sse2.h"
#include "simde/x86/avx.h"

#define HYD_MAX_DIMS 8

#define HYD_SIMD_FLOAT64_WIDTH 2
#define HYD_SIMD_FLOAT32_WIDTH 4

typedef simde__m128d hyd_float64x2_t;
typedef simde__m128 hyd_float32x4_t;
typedef simde__m256d hyd_float64x4_t;

static inline hyd_float64x2_t hyd_vec_loadu_f64(double* addr) {
    return simde_mm_loadu_pd(addr);
}

static inline hyd_float64x2_t hyd_vec_load_f64(double* addr) {
    return simde_mm_load_pd(addr);
}

static inline void hyd_vec_storeu_f64(double* addr, hyd_float64x2_t v) {
    simde_mm_storeu_pd(addr, v);
}

static inline void hyd_vec_store_f64(double* addr, hyd_float64x2_t v) {
    simde_mm_store_pd(addr, v);
}

static inline hyd_float64x2_t hyd_vec_add_f64(hyd_float64x2_t a, hyd_float64x2_t b) {
    return simde_mm_add_pd(a, b);
}

static inline hyd_float64x2_t hyd_vec_sub_f64(hyd_float64x2_t a, hyd_float64x2_t b) {
    return simde_mm_sub_pd(a, b);
}

static inline hyd_float64x2_t hyd_vec_mul_f64(hyd_float64x2_t a, hyd_float64x2_t b) {
    return simde_mm_mul_pd(a, b);
}

static inline hyd_float64x2_t hyd_vec_div_f64(hyd_float64x2_t a, hyd_float64x2_t b) {
    return simde_mm_div_pd(a, b);
}

static inline hyd_float64x2_t hyd_vec_set1_f64(double v) {
    return simde_mm_set1_pd(v);
}

static inline hyd_float64x2_t hyd_vec_zero_f64(void) {
    return simde_mm_setzero_pd();
}

static inline hyd_float32x4_t hyd_vec_loadu_f32(float* addr) {
    return simde_mm_loadu_ps(addr);
}

static inline hyd_float32x4_t hyd_vec_load_f32(float* addr) {
    return simde_mm_load_ps(addr);
}

static inline void hyd_vec_storeu_f32(float* addr, hyd_float32x4_t v) {
    simde_mm_storeu_ps(addr, v);
}

static inline void hyd_vec_store_f32(float* addr, hyd_float32x4_t v) {
    simde_mm_store_ps(addr, v);
}

static inline hyd_float32x4_t hyd_vec_add_f32(hyd_float32x4_t a, hyd_float32x4_t b) {
    return simde_mm_add_ps(a, b);
}

static inline hyd_float32x4_t hyd_vec_sub_f32(hyd_float32x4_t a, hyd_float32x4_t b) {
    return simde_mm_sub_ps(a, b);
}

static inline hyd_float32x4_t hyd_vec_mul_f32(hyd_float32x4_t a, hyd_float32x4_t b) {
    return simde_mm_mul_ps(a, b);
}

static inline hyd_float32x4_t hyd_vec_div_f32(hyd_float32x4_t a, hyd_float32x4_t b) {
    return simde_mm_div_ps(a, b);
}

static inline hyd_float32x4_t hyd_vec_set1_f32(float v) {
    return simde_mm_set1_ps(v);
}

static inline hyd_float32x4_t hyd_vec_zero_f32(void) {
    return simde_mm_setzero_ps();
}

static inline double hyd_vec_reduce_add_f64(hyd_float64x2_t v) {
    return simde_mm_cvtsd_f64(v) + simde_mm_cvtsd_f64(simde_mm_unpackhi_pd(v, v));
}

static inline double hyd_vec_reduce_mul_f64(hyd_float64x2_t v) {
    return simde_mm_cvtsd_f64(v) * simde_mm_cvtsd_f64(simde_mm_unpackhi_pd(v, v));
}

static inline hyd_float64x4_t hyd_vec_loadu_f64x4(double* addr) {
    return simde_mm256_loadu_pd(addr);
}

static inline void hyd_vec_storeu_f64x4(double* addr, hyd_float64x4_t v) {
    simde_mm256_storeu_pd(addr, v);
}

static inline hyd_float64x4_t hyd_vec_add_f64x4(hyd_float64x4_t a, hyd_float64x4_t b) {
    return simde_mm256_add_pd(a, b);
}

static inline hyd_float64x4_t hyd_vec_sub_f64x4(hyd_float64x4_t a, hyd_float64x4_t b) {
    return simde_mm256_sub_pd(a, b);
}

static inline hyd_float64x4_t hyd_vec_mul_f64x4(hyd_float64x4_t a, hyd_float64x4_t b) {
    return simde_mm256_mul_pd(a, b);
}

static inline hyd_float64x4_t hyd_vec_div_f64x4(hyd_float64x4_t a, hyd_float64x4_t b) {
    return simde_mm256_div_pd(a, b);
}

static inline hyd_float64x4_t hyd_vec_set1_f64x4(double v) {
    return simde_mm256_set1_pd(v);
}

static inline hyd_float64x4_t hyd_vec_zero_f64x4(void) {
    return simde_mm256_setzero_pd();
}

static inline hyd_float64x4_t hyd_vec_sqrt_f64x4(hyd_float64x4_t v) {
    return simde_mm256_sqrt_pd(v);
}

static inline hyd_float64x4_t hyd_vec_log_f64x4(hyd_float64x4_t v) {
    double lanes[4];
    simde_mm256_storeu_pd(lanes, v);
    lanes[0] = log(lanes[0]); lanes[1] = log(lanes[1]);
    lanes[2] = log(lanes[2]); lanes[3] = log(lanes[3]);
    return simde_mm256_loadu_pd(lanes);
}

static inline hyd_float64x4_t hyd_vec_exp_f64x4(hyd_float64x4_t v) {
    double lanes[4];
    simde_mm256_storeu_pd(lanes, v);
    lanes[0] = exp(lanes[0]); lanes[1] = exp(lanes[1]);
    lanes[2] = exp(lanes[2]); lanes[3] = exp(lanes[3]);
    return simde_mm256_loadu_pd(lanes);
}

static inline hyd_float64x4_t hyd_vec_erf_f64x4(hyd_float64x4_t v) {
    double lanes[4];
    simde_mm256_storeu_pd(lanes, v);
    lanes[0] = erf(lanes[0]); lanes[1] = erf(lanes[1]);
    lanes[2] = erf(lanes[2]); lanes[3] = erf(lanes[3]);
    return simde_mm256_loadu_pd(lanes);
}

static inline double hyd_vec_reduce_add_f64x4(hyd_float64x4_t v) {
    simde__m128d lo = simde_mm256_extractf128_pd(v, 0);
    simde__m128d hi = simde_mm256_extractf128_pd(v, 1);
    simde__m128d s  = simde_mm_add_pd(lo, hi);
    return simde_mm_cvtsd_f64(s) + simde_mm_cvtsd_f64(simde_mm_unpackhi_pd(s, s));
}

static inline double hyd_vec_reduce_mul_f64x4(hyd_float64x4_t v) {
    simde__m128d lo = simde_mm256_extractf128_pd(v, 0);
    simde__m128d hi = simde_mm256_extractf128_pd(v, 1);
    simde__m128d p  = simde_mm_mul_pd(lo, hi);
    return simde_mm_cvtsd_f64(p) * simde_mm_cvtsd_f64(simde_mm_unpackhi_pd(p, p));
}

static inline hyd_float64x2_t hyd_vec_sqrt_f64(hyd_float64x2_t v) {
    return simde_mm_sqrt_pd(v);
}

static inline hyd_float64x2_t hyd_vec_log_f64(hyd_float64x2_t v) {
    double lanes[2];
    simde_mm_storeu_pd(lanes, v);
    lanes[0] = log(lanes[0]);
    lanes[1] = log(lanes[1]);
    return simde_mm_loadu_pd(lanes);
}

static inline hyd_float64x2_t hyd_vec_exp_f64(hyd_float64x2_t v) {
    double lanes[2];
    simde_mm_storeu_pd(lanes, v);
    lanes[0] = exp(lanes[0]);
    lanes[1] = exp(lanes[1]);
    return simde_mm_loadu_pd(lanes);
}

static inline hyd_float64x2_t hyd_vec_erf_f64(hyd_float64x2_t v) {
    double lanes[2];
    simde_mm_storeu_pd(lanes, v);
    lanes[0] = erf(lanes[0]);
    lanes[1] = erf(lanes[1]);
    return simde_mm_loadu_pd(lanes);
}

typedef struct {
    int64_t elems[HYD_MAX_DIMS];
    int ndims;
} hyd_tuple_t;

typedef struct {
    unsigned char* data;
    HYD_ATOMIC_INT64 refcount;
    /* The elements are arrays (hyd_array_t*, NULL when unset), each holding
     * a reference of its own, released with the storage. */
    int nested;
    /* Nonzero when data came from mmap (a large zeroed allocation): the
     * mapping's length, for munmap. */
    size_t mapped;
#ifdef HYD_RC_CHECK
    size_t bytes;
    int rooted;
#endif
} hyd_array_storage_t;

typedef struct hyd_array_s {
    hyd_array_storage_t* storage;
    unsigned char* data;
    size_t elem_size;
    hyd_tuple_t shape;
#ifdef HYD_RC_CHECK
    uint64_t rc_magic;
    int rc_root;
    struct hyd_array_s* rc_prev;
    struct hyd_array_s* rc_next;
#endif
} hyd_array_t;

/* Float addition whose partial results start at -0.0, the exact identity
 * (see 'Redop' in CFGCore.hs). */
#ifdef _OPENMP
#pragma omp declare reduction(hyd_fadd_neg0 : double : omp_out += omp_in) initializer(omp_priv = -0.0)
#endif

/* Reference-count checker, enabled by compiling with -DHYD_RC_CHECK (the
 * compiler's --cflags=-DHYD_RC_CHECK).  It tracks every live array header
 * and storage, and at exit reports:
 *   - headers and storages still live that no root holds (leaks).  Roots are
 *     the memoised caches and the printed result of main, which generated
 *     code marks with HYD_RC_ROOT, and the arrays held by the elements of a
 *     reachable array of arrays;
 *   - reference-count operations (alloc, view, free) made inside an OpenMP
 *     parallel region.
 * A freed header is poisoned (data and storage set to NULL) and never
 * returned to malloc, so freeing it again aborts and reading through it
 * faults. */
#ifdef HYD_RC_CHECK
#ifdef _OPENMP
#include <omp.h>
#endif

#define HYD_RC_LIVE 0x4859444c49564521ULL
#define HYD_RC_DEAD 0x48594444454144ULL

static int hyd_rc_lock_flag = 0;

static void hyd_rc_lock(void) {
    while (__atomic_exchange_n(&hyd_rc_lock_flag, 1, __ATOMIC_ACQUIRE)) {
    }
}

static void hyd_rc_unlock(void) {
    __atomic_store_n(&hyd_rc_lock_flag, 0, __ATOMIC_RELEASE);
}
static hyd_array_t* hyd_rc_headers = NULL;
static int64_t hyd_rc_header_allocs = 0;
static int64_t hyd_rc_header_frees = 0;
static int64_t hyd_rc_storage_allocs = 0;
static int64_t hyd_rc_storage_frees = 0;
static int64_t hyd_rc_parallel_ops = 0;

static int64_t hyd_shape_size(hyd_tuple_t shape);

static void hyd_rc_report(void) {
    int64_t live = 0, leaked = 0, rooted_storages = 0, leaked_storages = 0;
    size_t leaked_bytes = 0;
    for (hyd_array_t* h = hyd_rc_headers; h != NULL; h = h->rc_next) h->storage->rooted = 0;
    for (hyd_array_t* h = hyd_rc_headers; h != NULL; h = h->rc_next) {
        if (h->rc_root && !h->storage->rooted) {
            h->storage->rooted = 1;
            rooted_storages++;
        }
    }
    /* The arrays a rooted array of arrays holds are reachable too. */
    for (int changed = 1; changed;) {
        changed = 0;
        for (hyd_array_t* h = hyd_rc_headers; h != NULL; h = h->rc_next) {
            if (h->storage->rooted != 1 || !h->storage->nested) continue;
            hyd_array_t** elems = (hyd_array_t**)(void*)h->data;
            int64_t n = hyd_shape_size(h->shape);
            for (int64_t i = 0; i < n; i++) {
                hyd_array_t* e = elems[i];
                if (e == NULL || e->rc_root) continue;
                e->rc_root = 1;
                changed = 1;
                if (!e->storage->rooted) {
                    e->storage->rooted = 1;
                    rooted_storages++;
                }
            }
        }
    }
    for (hyd_array_t* h = hyd_rc_headers; h != NULL; h = h->rc_next) {
        live++;
        if (!h->rc_root) leaked++;
        if (!h->storage->rooted) {
            h->storage->rooted = 2; /* count each leaked storage once */
            leaked_storages++;
            leaked_bytes += h->storage->bytes;
        }
    }
    int64_t live_storages = hyd_rc_storage_allocs - hyd_rc_storage_frees;
    fprintf(stderr,
            "hyd-rc-check: headers alloc=%lld free=%lld live=%lld leaked=%lld; "
            "storages alloc=%lld free=%lld live=%lld leaked=%lld (%zu bytes); "
            "parallel-ops=%lld\n",
            (long long)hyd_rc_header_allocs, (long long)hyd_rc_header_frees,
            (long long)live, (long long)leaked,
            (long long)hyd_rc_storage_allocs, (long long)hyd_rc_storage_frees,
            (long long)live_storages, (long long)leaked_storages, leaked_bytes,
            (long long)hyd_rc_parallel_ops);
    if (live_storages != rooted_storages + leaked_storages) {
        fprintf(stderr, "hyd-rc-check: %lld live storage(s) have no live header\n",
                (long long)(live_storages - rooted_storages - leaked_storages));
    }
}

#ifndef HYD_RC_NO_REPORT
__attribute__((constructor)) static void hyd_rc_register(void) {
    atexit(hyd_rc_report);
}
#endif

static void hyd_rc_fail(const char* what, hyd_array_t* arr) {
    fprintf(stderr, "hyd-rc-check: %s (header %p)\n", what, (void*)arr);
    abort();
}

static void hyd_rc_note_op(void) {
#ifdef _OPENMP
    if (omp_in_parallel()) {
        __atomic_fetch_add(&hyd_rc_parallel_ops, 1, __ATOMIC_RELAXED);
    }
#endif
}

static void hyd_rc_check_live(hyd_array_t* arr, const char* what) {
    if (arr->rc_magic == HYD_RC_DEAD) hyd_rc_fail(what, arr);
    if (arr->rc_magic != HYD_RC_LIVE) hyd_rc_fail("not an array header", arr);
}

static void hyd_rc_track(hyd_array_t* arr, int new_storage) {
    hyd_rc_note_op();
    hyd_rc_lock();
    arr->rc_magic = HYD_RC_LIVE;
    arr->rc_root = 0;
    arr->rc_prev = NULL;
    arr->rc_next = hyd_rc_headers;
    if (hyd_rc_headers != NULL) hyd_rc_headers->rc_prev = arr;
    hyd_rc_headers = arr;
    hyd_rc_header_allocs++;
    if (new_storage) hyd_rc_storage_allocs++;
    hyd_rc_unlock();
}

static void hyd_rc_untrack(hyd_array_t* arr, int storage_freed) {
    hyd_rc_note_op();
    hyd_rc_lock();
    hyd_rc_check_live(arr, "header freed twice");
    if (arr->rc_prev != NULL) arr->rc_prev->rc_next = arr->rc_next;
    else hyd_rc_headers = arr->rc_next;
    if (arr->rc_next != NULL) arr->rc_next->rc_prev = arr->rc_prev;
    hyd_rc_header_frees++;
    if (storage_freed) hyd_rc_storage_frees++;
    arr->rc_magic = HYD_RC_DEAD;
    arr->storage = NULL;
    arr->data = NULL;
    hyd_rc_unlock();
}

static void hyd_rc_root(hyd_array_t* arr) {
    if (arr == NULL) return;
    hyd_rc_check_live(arr, "rooting a freed header");
    arr->rc_root = 1;
}
#define HYD_RC_ROOT(arr) hyd_rc_root(arr)
#else
#define HYD_RC_ROOT(arr) ((void)0)
#endif

static hyd_tuple_t hyd_tuple_make(int n, ...) {
    hyd_tuple_t t;
    t.ndims = n;
    va_list args;
    va_start(args, n);
    for (int i = 0; i < n; i++) {
        t.elems[i] = va_arg(args, int64_t);
    }
    va_end(args);
    return t;
}

static int64_t hyd_shape_size(hyd_tuple_t shape) {
    int64_t size = 1;
    for (int i = 0; i < shape.ndims; i++) {
        size *= shape.elems[i];
    }
    return size;
}

static hyd_tuple_t hyd_shape_init(hyd_tuple_t shape) {
    hyd_tuple_t out;
    if (shape.ndims <= 0) {
        out.ndims = 0;
        return out;
    }
    out.ndims = shape.ndims - 1;
    for (int i = 0; i < out.ndims; i++) {
        out.elems[i] = shape.elems[i];
    }
    return out;
}

static int64_t hyd_shape_last(hyd_tuple_t shape) {
    if (shape.ndims <= 0) {
        return 0;
    }
    return shape.elems[shape.ndims - 1];
}

static hyd_tuple_t hyd_slice_shape(hyd_tuple_t srcShape, hyd_tuple_t sliceSpecs) {
    hyd_tuple_t outShape;
    outShape.ndims = srcShape.ndims;
    for (int i = 0; i < srcShape.ndims; i++) {
        int64_t start = sliceSpecs.elems[i * 2];
        int64_t len = sliceSpecs.elems[i * 2 + 1];
        if (start == -1 && len == -1) {
            outShape.elems[i] = srcShape.elems[i];
        } else {
            outShape.elems[i] = len;
        }
    }
    return outShape;
}

static hyd_array_t* hyd_array_make_header(hyd_array_storage_t* storage, hyd_tuple_t shape, size_t elem_size) {
    hyd_array_t* arr = (hyd_array_t*)malloc(sizeof(hyd_array_t));
    arr->storage = storage;
    arr->data = storage->data;
    arr->elem_size = elem_size;
    arr->shape = shape;
    return arr;
}

/* Allocate an array with uninitialised contents, for a caller that
 * overwrites every element before anything reads it. */
static hyd_array_t* hyd_array_alloc_bytes_uninit(hyd_tuple_t shape, size_t elem_size) {
    int64_t size = hyd_shape_size(shape);
    hyd_array_storage_t* storage = (hyd_array_storage_t*)malloc(sizeof(hyd_array_storage_t));
    storage->data = (unsigned char*)malloc((size_t)size * elem_size);
    storage->refcount = 1;
    storage->nested = 0;
    storage->mapped = 0;
    hyd_array_t* arr = hyd_array_make_header(storage, shape, elem_size);
#ifdef HYD_RC_CHECK
    storage->bytes = (size_t)size * elem_size;
    hyd_rc_track(arr, 1);
#endif
    return arr;
}

/* Zeroed allocations at least this large are mapped straight from the OS:
 * their pages are zero on demand, so a large buffer the program only partly
 * writes costs only the pages it touches.  An
 * allocator that recycles freed blocks would zero the whole block again. */
#define HYD_MMAP_THRESHOLD ((size_t)64 << 20)
/* _POSIX_C_SOURCE hides the anonymous-mapping flag; its value is fixed by
 * each OS's ABI.  Elsewhere large allocations fall back to calloc. */
#if defined(MAP_ANONYMOUS)
#define HYD_MAP_ANON MAP_ANONYMOUS
#elif defined(MAP_ANON)
#define HYD_MAP_ANON MAP_ANON
#elif defined(__APPLE__)
#define HYD_MAP_ANON 0x1000
#elif defined(__linux__)
#define HYD_MAP_ANON 0x20
#endif

static hyd_array_t* hyd_array_alloc_bytes(hyd_tuple_t shape, size_t elem_size) {
    int64_t size = hyd_shape_size(shape);
    size_t bytes = (size_t)size * elem_size;
    hyd_array_storage_t* storage = (hyd_array_storage_t*)malloc(sizeof(hyd_array_storage_t));
    storage->mapped = 0;
#ifdef HYD_MAP_ANON
    if (bytes >= HYD_MMAP_THRESHOLD) {
        void* p = mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | HYD_MAP_ANON, -1, 0);
        if (p != MAP_FAILED) {
            storage->data = (unsigned char*)p;
            storage->mapped = bytes;
        }
    }
#endif
    if (!storage->mapped) storage->data = (unsigned char*)calloc((size_t)size, elem_size);
    storage->refcount = 1;
    storage->nested = 0;
    hyd_array_t* arr = hyd_array_make_header(storage, shape, elem_size);
#ifdef HYD_RC_CHECK
    storage->bytes = (size_t)size * elem_size;
    hyd_rc_track(arr, 1);
#endif
    return arr;
}

static hyd_array_t* hyd_array_alloc(hyd_tuple_t shape) {
    return hyd_array_alloc_bytes(shape, sizeof(int64_t));
}

/* An array of arrays, every element unset (NULL). */
static hyd_array_t* hyd_array_alloc_nested(hyd_tuple_t shape) {
    hyd_array_t* arr = hyd_array_alloc_bytes(shape, sizeof(hyd_array_t*));
    arr->storage->nested = 1;
    return arr;
}

static hyd_array_t* hyd_array_reshape_view(hyd_array_t* arr, hyd_tuple_t shape) {
#ifdef HYD_RC_CHECK
    hyd_rc_check_live(arr, "view of a freed header");
#endif
    int64_t srcSize = hyd_shape_size(arr->shape);
    int64_t dstSize = hyd_shape_size(shape);
    if (srcSize != dstSize) {
        fprintf(stderr,
                "hydrangea: reshape view size mismatch (%lld elements to %lld)\n",
                (long long)srcSize,
                (long long)dstSize);
        exit(1);
    }
    arr->storage->refcount += 1;
    hyd_array_t* view = hyd_array_make_header(arr->storage, shape, arr->elem_size);
#ifdef HYD_RC_CHECK
    hyd_rc_track(view, 0);
#endif
    return view;
}

/* A new reference to arr's storage, with a header of its own: every
 * reference owns a header, and hyd_array_free drops one. */
static hyd_array_t* hyd_array_retain(hyd_array_t* arr) {
    return hyd_array_reshape_view(arr, arr->shape);
}

/* A new array holding a copy of src's elements.  The elements of an array of
 * arrays are retained: each copy is a reference of its own. */
static hyd_array_t* hyd_array_alloc_copy(const hyd_array_t* src) {
    hyd_array_t* dst = hyd_array_alloc_bytes_uninit(src->shape, src->elem_size);
    memcpy(dst->data, src->data, (size_t)hyd_shape_size(src->shape) * src->elem_size);
    if (src->storage->nested) {
        dst->storage->nested = 1;
        hyd_array_t** elems = (hyd_array_t**)(void*)dst->data;
        int64_t n = hyd_shape_size(dst->shape);
        for (int64_t i = 0; i < n; i++) {
            if (elems[i] != NULL) elems[i] = hyd_array_retain(elems[i]);
        }
    }
    return dst;
}

static void hyd_array_free(hyd_array_t* arr) {
    if (arr == NULL) {
        return;
    }
#ifdef HYD_RC_CHECK
    hyd_rc_check_live(arr, "header freed twice");
#endif
    arr->storage->refcount -= 1;
    int storage_freed = arr->storage->refcount == 0;
    if (storage_freed) {
        if (arr->storage->nested) {
            hyd_array_t** elems = (hyd_array_t**)(void*)arr->storage->data;
            int64_t n = hyd_shape_size(arr->shape);
            for (int64_t i = 0; i < n; i++) hyd_array_free(elems[i]);
        }
        if (arr->storage->mapped) munmap(arr->storage->data, arr->storage->mapped);
        else free(arr->storage->data);
        free(arr->storage);
    }
#ifdef HYD_RC_CHECK
    hyd_rc_untrack(arr, storage_freed);
#else
    (void)storage_freed;
    free(arr);
#endif
}

/* Take ownership of arr's contents: arr itself when no other reference
 * shares its storage, otherwise a private copy (and arr's reference is
 * dropped).  Consumes arr.  Used before a loop writes into a buffer that
 * came from elsewhere, such as an iterate's initial state. */
static hyd_array_t* hyd_array_own(hyd_array_t* arr) {
#ifdef HYD_RC_CHECK
    hyd_rc_check_live(arr, "own of a freed header");
#endif
    if (arr->storage->refcount == 1) {
        return arr;
    }
    hyd_array_t* copy = hyd_array_alloc_copy(arr);
    hyd_array_free(arr);
    return copy;
}

/* Store v, a reference the element takes over, into element idx of an
 * array of arrays, releasing the array the element held before. */
static void hyd_array_set_array(hyd_array_t* arr, int64_t idx, hyd_array_t* v) {
    hyd_array_t** elems = (hyd_array_t**)(void*)arr->data;
    hyd_array_t* old = elems[idx];
    elems[idx] = v;
    hyd_array_free(old);
}

static int64_t hyd_array_length(hyd_array_t* arr) {
    return hyd_shape_size(arr->shape);
}

static int64_t hyd_array_ndims(hyd_array_t* arr) {
    return arr->shape.ndims;
}

static int64_t hyd_array_dim(hyd_array_t* arr, int dim) {
    return arr->shape.elems[dim];
}

static int64_t* hyd_array_data_int64(hyd_array_t* arr) {
    return (int64_t*)(void*)arr->data;
}

static double* hyd_array_data_f64(hyd_array_t* arr) {
    return (double*)(void*)arr->data;
}

static hyd_tuple_t hyd_flat_to_nd(int64_t flat, hyd_tuple_t shape) {
    hyd_tuple_t idx;
    idx.ndims = shape.ndims;
    int64_t remaining = flat;
    for (int i = shape.ndims - 1; i >= 0; i--) {
        idx.elems[i] = remaining % shape.elems[i];
        remaining /= shape.elems[i];
    }
    return idx;
}

static int64_t hyd_nd_to_flat(hyd_tuple_t nd, hyd_tuple_t shape) {
    int64_t flat = 0;
    int64_t stride = 1;
    for (int i = shape.ndims - 1; i >= 0; i--) {
        flat += nd.elems[i] * stride;
        stride *= shape.elems[i];
    }
    return flat;
}

typedef struct {
    int64_t key;
    int64_t idx;
} hyd_sort_index_entry_t;

/* LSD radix sort on hyd_sort_index_entry_t arrays by key, 8 bits per pass.
   Determines the number of passes from the actual max key so short-key
   workloads (e.g. packed row*ncols+col with nrows=ncols=4096) use only 3
   passes instead of 8, cutting sort time roughly in half versus qsort. */
static void hyd_radix_sort_entries(hyd_sort_index_entry_t* a,
                                   hyd_sort_index_entry_t* b,
                                   int64_t n) {
    /* Find max key to determine number of 8-bit passes needed. */
    int64_t max_key = 0;
    for (int64_t i = 0; i < n; i++) {
        if (a[i].key > max_key) max_key = a[i].key;
    }
    int passes = 0;
    int64_t mk = max_key;
    while (mk) { passes++; mk >>= 8; }
    if (passes == 0) passes = 1;

    hyd_sort_index_entry_t* src = a, *dst = b;
    for (int p = 0; p < passes; p++) {
        int shift = p * 8;
        int64_t count[256];
        memset(count, 0, sizeof(count));
        for (int64_t i = 0; i < n; i++) count[(src[i].key >> shift) & 0xFF]++;
        int64_t sum = 0;
        for (int j = 0; j < 256; j++) { int64_t c = count[j]; count[j] = sum; sum += c; }
        for (int64_t i = 0; i < n; i++) {
            int64_t d = (src[i].key >> shift) & 0xFF;
            dst[count[d]++] = src[i];
        }
        hyd_sort_index_entry_t* tmp = src; src = dst; dst = tmp;
    }
    /* After an odd number of passes the result lives in b; copy it back to a. */
    if (passes % 2 == 1) {
        memcpy(a, b, (size_t)n * sizeof(hyd_sort_index_entry_t));
    }
}

static hyd_array_t* hyd_sort_indices(hyd_array_t* keys) {
    if (keys->shape.ndims != 1 || keys->elem_size != sizeof(int64_t)) {
        fprintf(stderr, "hyd_sort_indices: expected a 1D int64 array\n");
        exit(1);
    }
    int64_t n = hyd_shape_size(keys->shape);
    hyd_array_t* out = hyd_array_alloc(keys->shape);
    int64_t* key_data = (int64_t*)(void*)keys->data;
    int64_t* out_data = (int64_t*)(void*)out->data;
    hyd_sort_index_entry_t* entries =
        (hyd_sort_index_entry_t*)malloc((size_t)n * sizeof(hyd_sort_index_entry_t));
    hyd_sort_index_entry_t* tmp =
        (hyd_sort_index_entry_t*)malloc((size_t)n * sizeof(hyd_sort_index_entry_t));
    if (entries == NULL || tmp == NULL) {
        fprintf(stderr, "hyd_sort_indices: allocation failed\n");
        exit(1);
    }
    for (int64_t i = 0; i < n; i++) {
        entries[i].key = key_data[i];
        entries[i].idx = i;
    }
    hyd_radix_sort_entries(entries, tmp, n);
    for (int64_t i = 0; i < n; i++) {
        out_data[i] = entries[i].idx;
    }
    free(entries);
    free(tmp);
    return out;
}

/* Inline (no trailing newline) variants are used to print the components of a
 * pair/tuple; the newline-terminated variants below are thin wrappers. */
static void hyd_print_int_inline(int64_t v) {
    printf("%lld", (long long)v);
}

static void hyd_print_int(int64_t v) {
    hyd_print_int_inline(v);
    printf("\n");
}

static void hyd_print_double_inline(double v) {
    printf("%.17g", v);
}

static void hyd_print_double(double v) {
    hyd_print_double_inline(v);
    printf("\n");
}

static void hyd_print_shape_suffix(hyd_array_t* arr) {
    printf(" (shape: [");
    for (int i = 0; i < arr->shape.ndims; i++) {
        if (i > 0) printf(", ");
        printf("%lld", (long long)arr->shape.elems[i]);
    }
    printf("])");
}

/* Print an array without the trailing newline, e.g. inside a pair. */
static void hyd_print_array_inline(hyd_array_t* arr) {
    int64_t size = hyd_shape_size(arr->shape);
    int64_t* data = (int64_t*)(void*)arr->data;
    printf("[");
    for (int64_t i = 0; i < size; i++) {
        if (i > 0) printf(", ");
        printf("%lld", (long long)data[i]);
    }
    printf("]");
    hyd_print_shape_suffix(arr);
}

static void hyd_print_array(hyd_array_t* arr) {
    hyd_print_array_inline(arr);
    printf("\n");
}

static void hyd_print_tuple(hyd_tuple_t t) {
    printf("(");
    for (int i = 0; i < t.ndims; i++) {
        if (i > 0) printf(", ");
        printf("%lld", (long long)t.elems[i]);
    }
    printf(")\n");
}

static inline double hyd_array_get_float(hyd_array_t* arr, int64_t idx) {
    double v;
    memcpy(&v, arr->data + ((size_t)idx * arr->elem_size), sizeof(double));
    return v;
}

static inline void hyd_array_set_float(hyd_array_t* arr, int64_t idx, double v) {
    memcpy(arr->data + ((size_t)idx * arr->elem_size), &v, sizeof(double));
}

static void hyd_print_float_array_inline(hyd_array_t* arr) {
    int64_t size = hyd_shape_size(arr->shape);
    printf("[");
    for (int64_t i = 0; i < size; i++) {
        if (i > 0) printf(", ");
        double v;
        memcpy(&v, arr->data + ((size_t)i * arr->elem_size), sizeof(double));
        printf("%.17g", v);
    }
    printf("]");
    hyd_print_shape_suffix(arr);
}

static void hyd_print_float_array(hyd_array_t* arr) {
    hyd_print_float_array_inline(arr);
    printf("\n");
}

static hyd_array_t* hyd_read_float_array_csv(const char* filename, hyd_tuple_t shape) {
    hyd_array_t* arr = hyd_array_alloc(shape);
    int64_t size = hyd_shape_size(shape);
    FILE* f = fopen(filename, "r");
    if (!f) { fprintf(stderr, "read_array_float: cannot open '%s'\n", filename); exit(1); }
    for (int64_t i = 0; i < size; i++) {
        if (i > 0) {
            int c;
            while ((c = fgetc(f)) != EOF && (c == ',' || c == ' ' || c == '\n' || c == '\r'));
            if (c == EOF) { fprintf(stderr, "read_array_float: too few values\n"); exit(1); }
            ungetc(c, f);
        }
        double val;
        if (fscanf(f, "%lf", &val) != 1) {
            fprintf(stderr, "read_array_float: parse error at element %lld\n", (long long)i);
            exit(1);
        }
        memcpy(arr->data + ((size_t)i * arr->elem_size), &val, sizeof(double));
    }
    fclose(f);
    return arr;
}

static hyd_array_t* hyd_read_array_csv(const char* filename, hyd_tuple_t shape) {
    hyd_array_t* arr = hyd_array_alloc(shape);
    int64_t size = hyd_shape_size(shape);
    FILE* f = fopen(filename, "r");
    if (!f) { fprintf(stderr, "read_array: cannot open '%s'\n", filename); exit(1); }
    for (int64_t i = 0; i < size; i++) {
        if (i > 0) {
            int c;
            /* Skip commas and whitespace */
            while ((c = fgetc(f)) != EOF && (c == ',' || c == ' ' || c == '\n' || c == '\r'));
            if (c == EOF) { fprintf(stderr, "read_array: too few values\n"); exit(1); }
            ungetc(c, f);
        }
        if (fscanf(f, "%lld", &((int64_t*)(void*)arr->data)[i]) != 1) {
            fprintf(stderr, "read_array: parse error at element %lld\n", (long long)i);
            exit(1);
        }
    }
    fclose(f);
    return arr;
}

/* Backwards-compatible extern helpers used by generated C. Some lowered
   code calls `getenv_int` / `getenv_string` and runtime helper files (in
   runtime/) provide these symbols. Declare them here so emitted C can
   call them without implicit-declaration warnings. */

extern int64_t getenv_int(const char* name);
extern const char* getenv_string(const char* name);

static int64_t hyd_get_env_int(const char* name) {
    char* val = getenv(name);
    if (!val) {
        fprintf(stderr, "get_env_int: environment variable '%s' not set\n", name);
        exit(1);
    }
    char* end;
    long result = strtol(val, &end, 10);
    if (*end != '\0' || val == end) {
        fprintf(stderr, "get_env_int: cannot parse '%s' as int\n", val);
        exit(1);
    }
    return result;
}

static const char* hyd_get_env_string(const char* name) {
    char* val = getenv(name);
    if (!val) {
        fprintf(stderr, "get_env_string: environment variable '%s' not set\n", name);
        exit(1);
    }
    return val;
}

/* Also declare the CSV write helpers (implemented in runtime/hyd_write_csv.c)
   so emitted C that calls `hyd_write_array_csv` / `hyd_write_array_csv_float`
   has prototypes available at compile time. */
extern int64_t hyd_write_array_csv(hyd_array_t* arr, const char* filename);
extern int64_t hyd_write_array_csv_float(hyd_array_t* arr, const char* filename);

#endif /* HYDRANGEA_RUNTIME_H */
