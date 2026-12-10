using A.B;

class Main {
    void Unbound() {
        // ERROR:
        Use(helper);
    }

    // The parameter hides the members of the imported namespace.
    void Shadowed(int helper) {
        Use(helper);
    }
}
