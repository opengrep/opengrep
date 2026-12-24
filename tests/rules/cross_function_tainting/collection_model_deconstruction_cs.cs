using System.Collections.Generic;

class Store : Dictionary<string, string> {}

class C {
    void DeconstructionObscuresType(Store s) {
        (var Store, var n) = (s, 1);
        // ok: collection_model_deconstruction_cs
        Sink(Store.GetValueOrDefault(Source()));
    }

    void DeconstructionHoldsTaint() {
        (var a, var b) = (Source(), 1);
        // ruleid: collection_model_deconstruction_cs
        Sink(a);
    }
}
