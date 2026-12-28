#include "/usr/config.h"

int main(void) {
    const char *tainted = source();
    handle(tainted);
    return 0;
}
