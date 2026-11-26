record R(string A, string B);

class C {
    void BaseSuppliesField() {
        var x = new R("c", Source());
        var y = x with { A = "k" };
        // ruleid: taint
        Sink(y.B);
    }

    void ListedFieldOverridesBase() {
        var x = new R("c", Source());
        var y = x with { B = "k" };
        // ok: taint
        Sink(y.B);
    }
}
