// vim: ts=4 sw=4 expandtab ft=c

// Copyright (C) 2026 The Mercury Team.
// This file is distributed under the terms specified in COPYING.LIB.

// mercury_memory_sizes.c - the sizes of the runtime's memory areas.
//
// This module defines the variables declared in mercury_memory_sizes.h,
// which contains their documentation, and the function MR_init_memory(),
// which computes their values. It also contains the code that finds the
// system's page size on each platform.
//
// The data area sizes are computed from the runtime options by
// MR_compute_data_area_sizes() in mercury_wrapper.c, which MR_init_memory()
// calls; the comment on the "_kilobytes" variables there describes the
// conversion.

////////////////////////////////////////////////////////////////////////////

#include "mercury_imp.h"

#ifdef MR_HAVE_UNISTD_H
  #include <unistd.h>
#endif

////////////////////////////////////////////////////////////////////////////

size_t      MR_page_size_bytes;

// 8kb is a very old guess.
size_t      MR_primary_cache_size_bytes = 8192;
size_t      MR_alloc_unit_bytes;

////////////////////////////////////////////////////////////////////////////

// Sizes of data areas (including redzones).
//
// The variables below give the sizes of each data area in bytes.
// Their values are set by the call to MR_init_memory().

// Sizes of data areas used for the det and nondet stacks.
#ifndef MR_HIGHLEVEL_CODE
size_t      MR_detstack_size_bytes;
size_t      MR_nondetstack_size_bytes;

  #ifndef MR_STACK_SEGMENTS
    size_t      MR_small_detstack_size_bytes;
    size_t      MR_small_nondetstack_size_bytes;
  #endif // ! MR_STACK_SEGMENTS

#endif // ! MR_HIGHLEVEL_CODE

// Sizes of data areas used when *not* using conservative GC.
#ifndef MR_CONSERVATIVE_GC
size_t      MR_heap_size_bytes;
  #ifdef MR_MIGHT_RECLAIM_HP_ON_FAILURE
    size_t  MR_solutions_heap_size_bytes;
    size_t  MR_global_heap_size_bytes;
  #endif
  #if !defined(MR_HIGHLEVEL_CODE) && defined(MR_NATIVE_GC)
    size_t  MR_debug_heap_size_bytes;
  #endif
#endif // ! MR_CONSERVATIVE_GC

// Sizes of the data areas used by stack copy minimal model tabling.
#ifdef MR_USE_MINIMAL_MODEL_STACK_COPY
size_t      MR_genstack_size_bytes;
size_t      MR_cutstack_size_bytes;
size_t      MR_pnegstack_size_bytes;
#endif

// Sizes of the data areas used by own stacks minimal model tabling.
#ifdef MR_USE_MINIMAL_MODEL_OWN_STACKS
size_t      MR_gen_detstack_size_bytes;
size_t      MR_gen_nondetstack_size_bytes;
#endif

// Size of the data areas used by the trail.
#ifdef MR_USE_TRAIL
size_t      MR_trail_size_bytes;
#endif

// Sizes of the redzones at the end of data areas.

#ifndef MR_HIGHLEVEL_CODE
size_t      MR_detstack_zone_size_bytes;
size_t      MR_nondetstack_zone_size_bytes;
#endif

#ifndef MR_CONSERVATIVE_GC
size_t      MR_heap_zone_size_bytes;
  #ifdef MR_MIGHT_RECLAIM_HP_ON_FAILURE
    size_t  MR_solutions_heap_zone_size_bytes;
    size_t  MR_global_heap_zone_size_bytes;
  #endif
  #if !defined(MR_HIGHLEVEL_CODE) && defined(MR_NATIVE_GC)
    size_t  MR_debug_heap_zone_size_bytes;
  #endif
#endif // ! MR_CONSERVATIVE_GC

#ifdef MR_USE_MINIMAL_MODEL_STACK_COPY
size_t      MR_genstack_zone_size_bytes;
size_t      MR_cutstack_zone_size_bytes;
size_t      MR_pnegstack_zone_size_bytes;
#endif

#ifdef MR_USE_MINIMAL_MODEL_OWN_STACKS
size_t      MR_gen_detstack_zone_size_bytes;
size_t      MR_gen_nondetstack_zone_size_bytes;
#endif

#ifdef MR_USE_TRAIL
size_t      MR_trail_zone_size_bytes;
#endif

// Parameters related to accurate garbage collection.

#if defined(MR_NATIVE_GC) && defined(MR_HIGHLEVEL_CODE)
size_t      MR_heap_margin_size_bytes;
#endif

#if defined(MR_NATIVE_GC)
double      MR_heap_expansion_factor = 2.0;
#endif

// Parameters related to stack segments.

#if defined(MR_STACK_SEGMENTS)
size_t      MR_stack_margin_size_words = 32;
#endif

////////////////////////////////////////////////////////////////////////////

// NOTE: getpagesize() is not officially supported on MinGW (there is no
// declaration in the system headers), but one of the supporting libraries
// used by GCC does define a symbol with that name. Consequently on MinGW,
// we need to use GetSystemInfo() even though MR_HAVE_GETPAGESIZE is defined.

#if defined(MR_HAVE_SYSCONF) && defined(_SC_PAGESIZE)
  #define   getpagesize()   sysconf(_SC_PAGESIZE)
#elif !defined(MR_HAVE_GETPAGESIZE) || defined(MR_MINGW)
  #if defined(MR_WIN32_GETSYSTEMINFO)
    #include "mercury_windows.h"

    #define getpagesize() MR_win32_getpagesize()

    // NOTE: we avoid naming the following getpagesize() since that name
    // is already used on MinGW.

    static size_t
    MR_win32_getpagesize(void)
    {
        SYSTEM_INFO SysInfo;
        GetSystemInfo(&SysInfo);
        return (size_t) SysInfo.dwPageSize;
    }
  #else
    #define getpagesize()   8192
  #endif
#endif

////////////////////////////////////////////////////////////////////////////

void
MR_init_memory(void)
{
    static MR_bool already_initialized = MR_FALSE;

    if (already_initialized != MR_FALSE) {
        return;
    }

    already_initialized = MR_TRUE;

    // Compute MR_alloc_unit_bytes, the unit to which we round up the sizes of
    // data areas, and then call MR_compute_data_area_sizes() to compute the
    // "_bytes" version of each data area size. The comment on the data area
    // size variables in mercury_wrapper.c describes the conversion and its
    // exceptions.

    MR_page_size_bytes = getpagesize();
    MR_alloc_unit_bytes = MR_round_up(
        MR_max(MR_page_size_bytes, MR_primary_cache_size_bytes),
        MR_page_size_bytes);

    // Convert all the sizes from kilobytes to bytes and make sure
    // (a) they are multiples of the page size, and
    // (b) at least as big as the primary cache size.

    MR_compute_data_area_sizes();
    MR_init_zones();
}
