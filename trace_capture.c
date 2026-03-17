#define _GNU_SOURCE
#include "trace_capture.h"
#include <dlfcn.h>
#include <stdint.h>
#include <string.h>

#if defined(__x86_64__)
typedef struct frame {
  struct frame *prev;
  void *ret;
} frame;
#elif defined(__aarch64__)
typedef struct frame {
  struct frame *prev;
  void *ret;
} frame;
#else
#error "only x86_64 and aarch64"
#endif

static size_t fp_walk(void **pcs, size_t cap, size_t skip) {
  frame *fp = (frame *)__builtin_frame_address(0);
  size_t out = 0;
  size_t seen = 0;

  while (fp && out < cap) {
    frame *next = fp->prev;
    void *pc = fp->ret;
    if (!pc || !next)
      break;

    uintptr_t cur = (uintptr_t)fp;
    uintptr_t nxt = (uintptr_t)next;

    if (nxt <= cur)
      break;
    if ((nxt & (sizeof(void *) - 1)) != 0)
      break;
    if ((nxt - cur) > (1u << 20))
      break;

    if (seen++ >= skip)
      pcs[out++] = pc;
    fp = next;
  }

  return out;
}

static const char *best_symbol(void *pc) {
  Dl_info info;
  if (dladdr(pc, &info) && info.dli_sname)
    return info.dli_sname;
  return "<?>";
}

static int keep_symbol(const char *s) {
  if (!s)
    return 0;
  if (strcmp(s, "_start") == 0)
    return 0;
  if (strcmp(s, "__libc_start_main") == 0)
    return 0;
  if (strcmp(s, "capture_trace_block") == 0)
    return 0;
  if (strcmp(s, "fp_walk") == 0)
    return 0;
  return 1;
}

void capture_trace_block(FILE *out, size_t skip) {
  void *pcs[128];
  const char *names[128];
  size_t n = fp_walk(pcs, 128, skip + 1);

  for (size_t i = 0; i < n; ++i) {
    names[i] = best_symbol(pcs[i]);
  }

  int seen_main = 0;
  for (size_t i = n; i > 0; --i) {
    const char *s = names[i - 1];
    if (!keep_symbol(s))
      continue;

    if (!seen_main) {
      if (strcmp(s, "main") != 0)
        continue;
      seen_main = 1;
    }

    fputs(s, out);
    fputc('\n', out);
  }

  fputc('\n', out);
  fflush(out);
}
