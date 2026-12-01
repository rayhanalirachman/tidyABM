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
 */
#include <setjmp.h>
#include <stdint.h>

#include <Rinternals.h>

#ifdef _WIN32
typedef jmp_buf tabm_jmp;
#define TABM_SETJMP(b) setjmp(b)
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
  SEXP token = PROTECT(R_MakeUnwindCont());
  tabm_jmp jmpbuf;
  if (TABM_SETJMP(jmpbuf)) {
    /* kept protected, as savvy does: R's unwind resets the stack */
    return (SEXP) ((uintptr_t) token | 1);
  }
  SEXP res = R_UnwindProtect(fun, data, tabm_jump, &jmpbuf, token);
  UNPROTECT(1);
  return res;
}
