import static a.b.Util.*;

class Main {
    void unbound() {
        // ERROR:
        use(helper);
    }

    // The parameter shadows the static import on demand.
    void shadowed(int helper) {
        use(helper);
    }
}
