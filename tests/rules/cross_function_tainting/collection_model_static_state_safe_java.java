import com.example.Registry;

class Static {
    void staticState() {
        Registry.add(source());
        // ruleid: collection_model_static_state_safe
        sink(Registry.get("k"));
    }

    void taintedKeyOfCleanState() {
        // ok: collection_model_static_state_safe
        sink(Registry.get(source()));
    }

    void cleanStaticState() {
        Registry.add("constant");
        // ok: collection_model_static_state_safe
        sink(Registry.get("k"));
    }
}
