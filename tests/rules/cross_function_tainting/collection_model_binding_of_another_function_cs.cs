static class Registry { }

class C {
    void StaticClass() {
        // ruleid: collection_model_binding_of_another_function_csharp
        Sink(Registry.ElementAt(Source()));
    }

    void Parameter(List<int> Registry) {
    }

    void Local() {
        var Registry = new List<int>();
    }

    void LocalInScope() {
        var Registry = new List<int>();
        // ok: collection_model_binding_of_another_function_csharp
        Sink(Registry.ElementAt(Source()));
    }
}
