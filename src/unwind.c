/*
 * R_UnwindProtect() for the Rust side ("Writing R Extensions", 6.12), with a
 * jump buffer that does not save the signal mask.
 *
 * savvy's wrapper uses setjmp(), which on macOS also saves the signal mask and
 * the signal stack: two system calls on every protected call, which cost more
 * than most of the work the Rust side protects (an allocation, a rounding).
 * sigsetjmp(buf, 0) saves neither. The rest is the same as savvy's wrapper: on
 * an R condition the token comes back tagged in its low bit, and the Rust side
 * hands it to savvy as `Error::Aborted`, which continues R's unwind.
 *
 * One preserved token serves every call: R writes to it only when a call jumps,
 * and the jump is continued from it before another can start.
 */
#include <setjmp.h>
#include <stdint.h>

#include <Rinternals.h>
#include <Rversion.h>

#ifdef _WIN32
typedef jmp_buf tabm_jmp;
#ifdef __x86_64__
/* no frame, so longjmp() only restores registers, as on Unix; with one it unwinds
 * the stack and can end the session with STATUS_BAD_STACK */
#define TABM_SETJMP(b) _setjmp(b, NULL)
#else
#define TABM_SETJMP(b) setjmp(b)
#endif
#define TABM_LONGJMP(b) longjmp(b, 1)
#else
typedef sigjmp_buf tabm_jmp;
#define TABM_SETJMP(b) sigsetjmp(b, 0)
#define TABM_LONGJMP(b) siglongjmp(b, 1)
#endif

static void tabm_jump(void *jmpbuf, Rboolean jump) {
  if (jump == TRUE) TABM_LONGJMP(*(tabm_jmp *) jmpbuf);
}

SEXP tidyabm_unwind_protect(SEXP (*fun)(void *data), void *data) {
  static SEXP token = NULL;
  if (token == NULL) {
    SEXP made = PROTECT(R_MakeUnwindCont());
    R_PreserveObject(made);
    UNPROTECT(1);
    token = made;
  }
  tabm_jmp jmpbuf;
  if (TABM_SETJMP(jmpbuf)) {
    return (SEXP) ((uintptr_t) token | 1);
  }
  return R_UnwindProtect(fun, data, tabm_jump, &jmpbuf, token);
}

/* Has `x` no attributes? 1 yes, 0 no, -1 this R cannot say (before 4.5) */
int tidyabm_bare(SEXP x) {
#if R_VERSION >= R_Version(4, 5, 0)
  return !ANY_ATTRIB(x);
#else
  return -1;
#endif
}

/* How many attributes has `x`? */
int tidyabm_attr_count(SEXP x) {
#if R_VERSION >= R_Version(4, 6, 0)
  return (int) R_getAttribCount(x);
#else
  return Rf_length(ATTRIB(x));
#endif
}

/* A new vector of `n` elements, with room for `cap` where R has resizable vectors (4.6) */
SEXP tidyabm_alloc_room(SEXPTYPE type, R_xlen_t n, R_xlen_t cap) {
#if R_VERSION >= R_Version(4, 6, 0)
  if (cap > n) {
    SEXP x = PROTECT(R_allocResizableVector(type, cap));
    R_resizeVector(x, n);
    UNPROTECT(1);
    return x;
  }
#endif
  return Rf_allocVector(type, n);
}

/* The longest tidyabm_set_length() can make `x`; 0 when its length is fixed */
R_xlen_t tidyabm_room(SEXP x) {
#if R_VERSION >= R_Version(4, 6, 0)
  return R_isResizable(x) ? R_maxLength(x) : 0;
#else
  return 0;
#endif
}

void tidyabm_set_length(SEXP x, R_xlen_t n) {
#if R_VERSION >= R_Version(4, 6, 0)
  R_resizeVector(x, n);
#endif
}
