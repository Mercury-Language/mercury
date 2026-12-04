// vim: ts=4 sw=4 expandtab ft=c

// Copyright (C) 2026 The Mercury Team.
// This file is distributed under the terms specified in COPYING.LIB.

// mercury_memory_sizes.h - the sizes of the runtime's memory areas.
//
// This module defines
//
// - the size of a page of memory, and the granularity we use when sizing
//   the memory zones that hold the runtime's data areas;
//
// - the sizes of the data areas themselves (the stacks, the heaps,
//   the trail, and the stacks used by minimal model tabling), and of the
//   redzones at their ends;
//
// - some related parameters, such as the heap and stack margins; and
//
// - MR_init_memory(), which computes the page size, the allocation unit
//   and the data area sizes.
//
// The name of each variable ends with the unit in which it is measured
// ("_bytes" or "_words"). The size variables are zero until MR_init_memory()
// has been called. It derives their values from the page size and from the
// runtime options. The rules for that conversion, including the cases in
// which a size is zero or is not rounded, are described with the
// corresponding "_kilobytes" variables in mercury_wrapper.c.
//
// See mercury_memory_zones.h for how memory zones (and their redzones)
// are laid out, and mercury_memory.h for the runtime's general-purpose
// memory allocation functions.

#ifndef MERCURY_MEMORY_SIZES_H
#define MERCURY_MEMORY_SIZES_H

#include <stddef.h>     // for size_t

////////////////////////////////////////////////////////////////////////////

// MR_round_up(amount, align) returns `amount' rounded up to the nearest
// alignment boundary. `align' must be a power of 2.

#define MR_round_up(amount, align)  ((((amount) - 1) | ((align) - 1)) + 1)

// MR_page_size_bytes is the size of a single page of memory.
// We need to know this to ensure that system calls that set up redzones
// specify memory areas that can be independently protected.
extern size_t       MR_page_size_bytes;

// MR_primary_cache_size_bytes is the size of the primary (i.e. level 1)
// cache.
extern size_t       MR_primary_cache_size_bytes;

// MR_alloc_unit_bytes is the granularity we use when sizing memory zones:
// it is the page size, rounded up to a multiple of the page size that is at
// least as large as the primary cache size. The sizes of data areas and of
// their redzones are rounded up to a multiple of it (with exceptions
// described in mercury_wrapper.c) and when a redzone is entered, the redzone
// is unprotected up to the next address that is a multiple of it.
extern size_t       MR_alloc_unit_bytes;

////////////////////////////////////////////////////////////////////////////

// Sizes of the data areas, *including* the redzone size.

// Sizes of data areas used for the det and nondet stacks.
#ifndef MR_HIGHLEVEL_CODE
  extern size_t       MR_detstack_size_bytes;
  extern size_t       MR_nondetstack_size_bytes;

  #ifndef MR_STACK_SEGMENTS
    extern size_t       MR_small_detstack_size_bytes;
    extern size_t       MR_small_nondetstack_size_bytes;
  #endif // ! MR_STACK_SEGMENTS

#endif // ! MR_HIGHLEVEL_CODE

// Sizes of data areas used when *not* using conservative GC.
#ifndef MR_CONSERVATIVE_GC
extern size_t       MR_heap_size_bytes;
  #ifdef MR_MIGHT_RECLAIM_HP_ON_FAILURE
    extern size_t   MR_solutions_heap_size_bytes;
    extern size_t   MR_global_heap_size_bytes;
  #endif
  #if !defined(MR_HIGHLEVEL_CODE) && defined(MR_NATIVE_GC)
    extern size_t   MR_debug_heap_size_bytes;
  #endif
#endif // ! MR_CONSERVATIVE_GC

// Sizes of the data areas used by stack copy minimal model tabling.
#ifdef MR_USE_MINIMAL_MODEL_STACK_COPY
extern size_t       MR_genstack_size_bytes;
extern size_t       MR_cutstack_size_bytes;
extern size_t       MR_pnegstack_size_bytes;
#endif

// Sizes of the data areas used by own stacks minimal model tabling.
#ifdef MR_USE_MINIMAL_MODEL_OWN_STACKS
extern size_t       MR_gen_detstack_size_bytes;
extern size_t       MR_gen_nondetstack_size_bytes;
#endif

// Size of the data areas used by the trail.
#ifdef MR_USE_TRAIL
extern size_t       MR_trail_size_bytes;
#endif

// Sizes of the redzones at the end of data areas.

#ifndef MR_HIGHLEVEL_CODE
extern size_t       MR_detstack_zone_size_bytes;
extern size_t       MR_nondetstack_zone_size_bytes;
#endif

#ifndef MR_CONSERVATIVE_GC
extern size_t       MR_heap_zone_size_bytes;
  #ifdef MR_MIGHT_RECLAIM_HP_ON_FAILURE
    extern size_t   MR_solutions_heap_zone_size_bytes;
    extern size_t   MR_global_heap_zone_size_bytes;
  #endif
  #if !defined(MR_HIGHLEVEL_CODE) && defined(MR_NATIVE_GC)
    extern size_t   MR_debug_heap_zone_size_bytes;
  #endif
#endif // ! MR_CONSERVATIVE_GC

#ifdef MR_USE_MINIMAL_MODEL_STACK_COPY
extern size_t       MR_genstack_zone_size_bytes;
extern size_t       MR_cutstack_zone_size_bytes;
extern size_t       MR_pnegstack_zone_size_bytes;
#endif

#ifdef MR_USE_MINIMAL_MODEL_OWN_STACKS
extern size_t       MR_gen_detstack_zone_size_bytes;
extern size_t       MR_gen_nondetstack_zone_size_bytes;
#endif

#ifdef MR_USE_TRAIL
extern size_t       MR_trail_zone_size_bytes;
#endif

#if defined(MR_NATIVE_GC) && defined(MR_HIGHLEVEL_CODE)
// MR_heap_margin_size_bytes is used for accurate GC with the MLDS->C back-end.
// It is used to decide when to actually do a garbage collection.
// At each call to MR_GC_check(), which is normally done before
// each allocation, we check whether there is less than this
// amount of heap space still available, and if not, we call
// MR_garbage_collect().
//
// XXX Actually, this variable is only used to set the initial value
// of heap_zone->gc_threshold.
// The collector recomputes heap_zone->gc_threshold automatically at
// the end of each collection.
extern size_t       MR_heap_margin_size_bytes;
#endif // MR_NATIVE_GC && MR_HIGHLEVEL_CODE

#if defined(MR_NATIVE_GC)
// After each collection, both the LLDS and MLDS versions of the accurate
// collector let the heap grow to MR_heap_expansion_factor times the amount
// of heap still in use (but never less than the previous limit) before the
// next collection. (See mercury_accurate_gc.c.)
extern double       MR_heap_expansion_factor;
#endif

#if defined(MR_STACK_SEGMENTS)
// When we use stack segments, we reserve the last MR_stack_margin_size_words
// words of each stack segment for leaf procedures. This way, leaf procedures
// that do not need this much stack space can allocate their stack space
// *without* incurring the cost of a test.
//
// MR_stack_margin_size_words is never consulted directly; instead, its value
// is used to set the MR_zone_extend_threshold field in a stack's memory zone.
//
// The value of MR_stack_margin_size_words should always match the value of
// max_leaf_stack_frame_size in compiler/llds_out_instr.m.
extern size_t       MR_stack_margin_size_words;
#endif // MR_STACK_SEGMENTS

////////////////////////////////////////////////////////////////////////////

// MR_init_memory() prepares the runtime for the creation of memory zones.
// It does the following:
//
// - sets MR_page_size_bytes to the system's page size;
//
// - sets MR_alloc_unit_bytes, the granularity used when sizing zones,
//   from the page size and MR_primary_cache_size_bytes;
//
// - calls MR_compute_data_area_sizes() to set the "_bytes" size variables
//   above from the sizes given by the runtime options; and
//
// - initializes the memory zone allocator by calling MR_init_zones().
//
// Despite its name, it does not allocate the data areas themselves; their
// zones are created later, when the primordial engine and context are
// created.
//
// It must be called during startup, while the program is still single
// threaded:
// - after the runtime options have been processed (since it uses
//   the sizes they specify, and MR_primary_cache_size_bytes);
// - after the garbage collector (if any) has been initialized (since
//   MR_init_zones() can allocate GC memory); and
// - before any memory zone is created.
//
// Calls after the first have no effect.
extern  void    MR_init_memory(void);

#endif // not MERCURY_MEMORY_SIZES_H
