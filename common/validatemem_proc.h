

#ifndef RADIUM_COMMON_VALIDATE_MEM_PROC_H
#define RADIUM_COMMON_VALIDATE_MEM_PROC_H

#include <stdio.h>

#include "threading_lowlevel.h"
#include "../crashreporter/crashreporter_proc.h"


#if 0

#if !defined(RELEASE)
  // Probably want to comment out the line below if compiling with -fsanitize=thread
  #if !defined DISABLE_BDWGC
    #if FOR_LINUX
      #define VALIDATE_MEM 1 // VALIDATE_MEM validates mem allocated by bdwgc that fsanitize=address doesn't. However, for best memory validation, DISABLE_BDWGC should be defined instead.
    #endif
  #endif
#endif

#endif

#if defined(RELEASE)
  #if defined(VALIDATE_MEM)
    #error "oops"
  #endif
#endif



typedef void *(*MemoryAllocator)(size_t size);
typedef void (*MemoryFreeer)(void* mem);

#ifdef __cplusplus
extern "C" {
#endif
  void V_validate(void *mem);
  void V_validate_all(void);
  void V_run_validation_thread(void); // Is run automatically unless DONT_RUN_VALIDATION_THREAD is defined
  
  void *V_alloc(MemoryAllocator allocator, int size, const char *filename, int linenumber);

  void V_free_actual_mem_real_start(MemoryFreeer freeer, void *actual_mem_real_start);
  void V_free_it(MemoryFreeer freeer, void *allocated_mem);

  // too complicated:
  //void *V_realloc_it(MemoryFreeer freeer, void *ptr, size_t size, const char *filename, int linenumber);

  // Use these ones instead of V_realloc_it, and realloc manually.
  MemoryAllocator V_get_MemoryAllocator(void *mem);
  int V_get_size(void *mem);
  
  void *V_allocated_mem_real_start(void *allocated_mem);
  
  void *V_malloc__(size_t size, const char *filename, int linenumber);
  char *V_strdup__(const char *s, const char *filename, int linenumber);
  char *V_wcsdup__(const wchar_t *s, const char *filename, int linenumber);
  void *V_calloc__(size_t n, size_t size, const char *filename, int linenumber);
  void V_free__(void *ptr);
  void *V_realloc__(void *ptr, size_t size, const char *filename, int linenumber);
#ifdef __cplusplus
}
#endif




#if !defined(VALIDATE_MEM)


static inline void* my_calloc(size_t size1,size_t size2) __attribute__((returns_nonnull));

static inline void* my_calloc(size_t size1,size_t size2) {
  size_t size = size1*size2;

  // malloc(0) returns a pointer to a zero-size object. ASAN then describes it
  // as a 1-byte region but marks it entirely poisoned, so V_free's debugging
  // memset below writes out of bounds. Allocate at least one byte, which is
  // what glibc's malloc(0) effectively returns anyway.
  if (size==0)
    size = 1;

  // 1. allocate
  //

  char*  ret  = (char*)malloc(size);
  if (ret==NULL){
    char temp[128];
    snprintf(temp, 127, "Program has run out of memory (%d*%d). Expect program to crash", (int)size1, (int)size2);
    SYSTEM_show_error_message(temp);
    //RWarning(temp); // Don't show assertion reporter since this will block a crash reporter from being displayed.
    return ret; //calloc(1, size2);
  }
  
  // 2. Ensure the memory is physically available.
  //
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-align"
  int64_t *ret64 = (int64_t*)ret;
#pragma clang diagnostic pop
  
  size_t s2=size/sizeof(int64_t);

#pragma GCC diagnostic push
#if !defined(__clang__)
#  pragma GCC diagnostic ignored "-Wstringop-overflow="
#endif
  for(size_t i=0;i<s2;i++)
    ret64[i]=0;
#pragma GCC diagnostic pop
  
  for(size_t i=s2*sizeof(int64_t);i<size;i++)
    ret[i] = 0;
  
  return ret;
}

#  if defined(RELEASE)
#    define V_malloc(size) malloc(size)
#    define V_strdup(s) strdup(s)
#    define V_wcsdup(s) wcsdup(s)
#    define V_calloc(n, size) my_calloc(n, size)
#    define V_calloc_nomemtypechecks(n, size) V_calloc(n, size)
#    define V_free(ptr) free((void*)ptr)
#    define V_free_function free
#    define V_realloc(ptr, size) realloc(ptr, size);

#  else // RELEASE -> !RELEASE

#    define V_free_function V_free

static inline void assert_allowed_to_alloc(void){
#if 0
  
  if (PLAYER_current_thread_has_lock())
    abort();

  if (THREADING_is_runner_thread())
    abort();

#if !defined(FOR_MACOSX)
  if (THREADING_has_player_thread_priority())
    abort();
#endif
  
#else // 0 -> !0

  const bool has_lock = PLAYER_current_thread_has_lock();
  const bool is_runner = THREADING_is_runner_thread();

  if (has_lock || is_runner){

    if (CRASHREPORTER_is_processing_plugin()){

      // Plugins are outside our control and may allocate on an RT thread
      // (e.g. JUCE's VST3 HostBufferMapper). Print an error instead of
      // asserting in that case. Only print once per thread to avoid flooding
      // the terminal (many plugins allocate on every processBlock).
      static __thread bool has_warned = false;

      if (!has_warned){
        has_warned = true;
        fprintf(stderr,
                "\033[31m"
                "Error: Memory allocation from an RT thread while processing a plugin.\n"
                "This is not allowed in Radium, but the allocation was most likely\n"
                "done by the plugin, so it is not treated as an assertion failure.\n"
                "\033[0m");
      }

    }else{

      R_ASSERT(!has_lock);
      R_ASSERT(!is_runner);

    }
  }

  #if 0
    #if !defined(FOR_MACOSX)
      #if defined(COMPILING_RADIUM)
  if (!ATOMIC_GET(is_starting_up)) // turn off check for now. @#$@#$ juce.
      #endif
    R_ASSERT(!THREADING_has_player_thread_priority());
    #endif
  #endif
#endif // !0
}

static inline void *V_malloc(size_t size){
  assert_allowed_to_alloc();

  // See my_calloc: avoid zero-byte allocations so that V_free's debugging
  // memset stays inside the allocation under ASAN. Reached e.g. from
  // "operator new(0)" inside LLVM.
  if (size==0)
    size = 1;

  return malloc(size);
}
static inline char *V_strdup(const char *s){
  R_ASSERT(MIXER_is_saving() || !PLAYER_current_thread_has_lock());
  return strdup(s);
}
static inline wchar_t *V_wcsdup(const wchar_t *s){
  R_ASSERT(MIXER_is_saving() || !PLAYER_current_thread_has_lock());
  return wcsdup(s);
}


static inline void *V_calloc_nomemtypechecks(size_t n, size_t size)  __attribute__((returns_nonnull));

static inline void *V_calloc_nomemtypechecks(size_t n, size_t size){
  assert_allowed_to_alloc();
  return my_calloc(n,size);
}


#ifndef __clang__
#  include <stdlib.h>
#  if defined(FOR_LINUX)
#    if !defined(RELEASE)
#      include <malloc.h>
#    endif
#  endif
#endif

static inline void V_free(void *ptr){
  assert_allowed_to_alloc();
  
#ifndef __clang__
#if defined(FOR_LINUX)
#if !defined(RELEASE)
  if (ptr != NULL)
    memset(ptr, -1, malloc_usable_size(ptr)); // for debugging. Crashes faster if something is wrong.
#endif
#endif
#endif

  free(ptr);
}

static inline void *V_realloc(void *ptr, size_t size){
  assert_allowed_to_alloc();
  return realloc(ptr, size);
}

#  if defined(__cplusplus) && !defined(RADIUM_IS_TESTING)

#    define V_malloc(a) AllocTypeCheckerHelperHack1<size_t>(V_malloc, a)
#    define V_calloc(n,size) AllocTypeCheckerHelperHack2<size_t,size_t>(V_calloc_nomemtypechecks, n, size)
#    define V_realloc(ptr,size) AllocTypeCheckerHelperHack2<void*,size_t>(V_realloc, ptr, size)

template <typename T>
static inline void safe_V_free(T* ptr) {
	static_assert(std::is_same<T,void>::value || std::is_trivial<T>::value, "V_free on non-trivial type");
	V_free(ptr);
}

#define V_free(Ptr) safe_V_free(Ptr)

#  else // __cplusplus -> !__cplusplus

#    define V_calloc(n,size) V_calloc_nomemtypechecks(n, size)

#  endif // !__cplusplus

#  endif // !RELEASE

static inline void V_shutdown(void){
}
  
#else // !defined(VALIDATE_MEM) -> defined(VALIDATE_MEM)

#  define V_malloc(size) V_malloc__(size, __FILE__, __LINE__)
#  define V_strdup(s) V_strdup__(s, __FILE__, __LINE__)
#  define V_wcsdup(s) V_wcsdup__(s, __FILE__, __LINE__)
#  define V_calloc(n, size) V_calloc__(n, size, __FILE__, __LINE__)
#  define V_free(ptr) V_free__((void*)(ptr))
#  define V_realloc(ptr, size) V_realloc__((void*)ptr, size, __FILE__, __LINE__)

#  ifdef __cplusplus
extern "C" {
#  endif
  void V_shutdown(void);
#  ifdef __cplusplus
}
#  endif

#endif // !RELEASE



#if 0

  // This can be added to various files

  void *V_malloc__(size_t size, const char *filename, int linenumber);
  char *V_strdup__(const char *s, const char *filename, int linenumber);
  void *V_calloc__(size_t n, size_t size, const char *filename, int linenumber);
  void V_free__(void *ptr);
  void *V_realloc__(void *ptr, size_t size, const char *filename, int linenumber);

  #define V_malloc(size) V_malloc__(size, __FILE__, __LINE__)
  #define V_strdup(s) V_strdup__(s, __FILE__, __LINE__)
  #define V_calloc(n, size) V_calloc__(n, size, __FILE__, __LINE__)
  #define V_free(ptr) V_free__((void*)(ptr))
  #define V_realloc(ptr, size) V_realloc__((void*)ptr, size, __FILE__, __LINE__)

  #define malloc(a) V_malloc(a)
  #define strdup(s) V_strdup(s)
  #define calloc(a,b) V_calloc(a,b)
  #define realloc(a,b) V_realloc(a,b)
  #define free(a) V_free(a)

#endif

  
#endif // defined(VALIDATE_MEM)

