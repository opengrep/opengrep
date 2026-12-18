class Used {
public:
    Used(char *x) {
        // ruleid: cpp-constructor-rule-for-c-and-cpp
        sink(x);
    }
};

class Unused {
public:
    Unused(char *x) {
        // ok: cpp-constructor-rule-for-c-and-cpp
        sink("a");
    }
};

void run() {
    Used *q = new Used(source());
    Unused *r = new Unused(source());
}
