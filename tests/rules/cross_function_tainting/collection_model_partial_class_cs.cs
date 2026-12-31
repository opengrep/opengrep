class Store {}

partial class Part {
    void MemberOfAnotherPartMayObscureType() {
        // ok: collection_model_partial_class_csharp
        Sink(Store.GetValueOrDefault(Source()));
    }

    class Nested {
        void MemberOfTheEnclosingPartialClass() {
            // ok: collection_model_partial_class_csharp
            Sink(Store.GetValueOrDefault(Source()));
        }
    }
}

class Whole {
    void TypeOfTheFile() {
        // ruleid: collection_model_partial_class_csharp
        Sink(Store.GetValueOrDefault(Source()));
    }
}
