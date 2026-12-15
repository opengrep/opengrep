using namespace a::b;

void unbound() {
    // ERROR:
    use(helper);
}

// The parameter hides the members of the namespace.
void shadowed(int helper) {
    use(helper);
}
