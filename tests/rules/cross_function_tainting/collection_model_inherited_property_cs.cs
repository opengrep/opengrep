using System.Collections.Generic;

class Store : Dictionary<string, string> {}

class Base {
    protected Store Store { get; set; }
}

class A : Base {
    void PropertyObscuresType() {
        // ok: collection_model_inherited_property
        Sink(Store.GetValueOrDefault(Source()));
    }

    void PropertyHoldsTaint() {
        Store.Add("k", Source());
        // ruleid: collection_model_inherited_property
        Sink(Store.GetValueOrDefault("k"));
    }
}
