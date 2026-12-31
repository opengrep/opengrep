using Cache = Com.Example.Cache;

static class Registry { }

class C {
    void StaticClass() {
        // ruleid: collection_model_static_call_csharp
        Sink(Registry.ElementAt(Source()));
    }

    void StaticClassOfAConstant() {
        // ok: collection_model_static_call_csharp
        Sink(Registry.ElementAt(0));
    }

    void UsingAlias() {
        // ruleid: collection_model_static_call_csharp
        Sink(Cache.ElementAt(Source()));
    }
}
