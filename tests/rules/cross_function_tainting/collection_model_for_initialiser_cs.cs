using System.Collections.Generic;

class Store : Dictionary<string, string> {}

class C {
    void ForInitialiserObscuresType(Dictionary<string, string> d) {
        for (var Store = d; ; ) {
            // ok: collection_model_for_initialiser
            Sink(Store.GetValueOrDefault(Source()));
        }
    }

    void ForInitialiserHoldsTaint(Dictionary<string, string> d) {
        for (var Store = d; ; ) {
            Store.Add("k", Source());
            // ruleid: collection_model_for_initialiser
            Sink(Store.GetValueOrDefault("k"));
        }
    }
}
