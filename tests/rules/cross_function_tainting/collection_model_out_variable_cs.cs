using System.Collections.Generic;

class Store : Dictionary<string, string> {}

class C {
    void OutVariableObscuresType(Dictionary<string, Store> d) {
        d.TryGetValue("k", out var Store);
        // ok: collection_model_out_variable_cs
        Sink(Store.GetValueOrDefault(Source()));
    }

    void OutVariableHoldsTaint(Dictionary<string, Store> d) {
        d.TryGetValue("k", out var Store);
        Store.Add("k", Source());
        // ruleid: collection_model_out_variable_cs
        Sink(Store.GetValueOrDefault("k"));
    }
}
