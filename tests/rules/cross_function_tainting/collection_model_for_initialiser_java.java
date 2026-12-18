import java.nio.file.Paths;
import java.util.Map;

class C {
    void forInitialiserObscuresType(Map<String, String> m) {
        for (Map<String, String> Paths = m; ; ) {
            // ok: collection_model_for_initialiser
            sink(Paths.get(source()));
        }
    }

    void forInitialiserHoldsTaint(Map<String, String> m) {
        for (Map<String, String> Paths = m; ; ) {
            Paths.put("k", source());
            // ruleid: collection_model_for_initialiser
            sink(Paths.get("k"));
        }
    }
}
