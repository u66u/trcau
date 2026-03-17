#include "trace_capture.h"
#include <stdio.h>
#include <string.h>

#if defined(__GNUC__)
#define NOINLINE __attribute__((noinline))
#else
#define NOINLINE
#endif

NOINLINE void db_execute(void) { capture_trace_block(stdout, 0); }
NOINLINE void parse_json(void) { capture_trace_block(stdout, 0); }
NOINLINE void alloc_buffer(void) { capture_trace_block(stdout, 0); }
NOINLINE void socket_send(void) { capture_trace_block(stdout, 0); }

NOINLINE void validate_request(void) { db_execute(); }
NOINLINE void sync_data(void) { db_execute(); }
NOINLINE void process_event(void) { db_execute(); }

NOINLINE void decode_user(void) { parse_json(); }
NOINLINE void decode_order(void) { parse_json(); }
NOINLINE void validate_payload(void) { parse_json(); }

NOINLINE void transform(void) { alloc_buffer(); }
NOINLINE void emit_metrics(void) { socket_send(); }

NOINLINE void api_handler(void) { validate_request(); }
NOINLINE void cron_job(void) { sync_data(); }
NOINLINE void webhook(void) { process_event(); }

NOINLINE void api_parse_user(void) { decode_user(); }
NOINLINE void api_parse_order(void) { decode_order(); }
NOINLINE void webhook_parse(void) { validate_payload(); }

NOINLINE void batch_processor(void) { transform(); }
NOINLINE void healthcheck(void) { emit_metrics(); }

NOINLINE int run_mode(const char *mode) {
  if (strcmp(mode, "db1") == 0)
    api_handler();
  else if (strcmp(mode, "db2") == 0)
    cron_job();
  else if (strcmp(mode, "db3") == 0)
    webhook();
  else if (strcmp(mode, "parse1") == 0)
    api_parse_user();
  else if (strcmp(mode, "parse2") == 0)
    api_parse_order();
  else if (strcmp(mode, "parse3") == 0)
    webhook_parse();
  else if (strcmp(mode, "alloc") == 0)
    batch_processor();
  else if (strcmp(mode, "socket") == 0)
    healthcheck();
  else
    return 1;
  return 0;
}

int main(int argc, char **argv) {
  if (argc != 2) {
    fprintf(stderr, "usage: %s MODE\n", argv[0]);
    return 2;
  }

  if (run_mode(argv[1]) != 0) {
    fprintf(stderr, "unknown mode: %s\n", argv[1]);
    return 2;
  }

  return 0;
}
