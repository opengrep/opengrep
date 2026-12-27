#include <stdio.h>
#include "handler.h"

static void sink(const char *x) {
    printf("%s", x);
}

void handle(const char *input) {
    // ok: test-include-backslash-unresolved
    sink(input);
}
