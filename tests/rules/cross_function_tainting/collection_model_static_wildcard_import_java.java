import static com.example.Holder.*;
import java.nio.file.Paths;

class C {
    void staticImportMayHideType() {
        // ok: collection_model_static_wildcard_import
        sink(Paths.get(source()));
    }

    void staticImportMayHoldTaint() {
        Paths.put("k", source());
        // ruleid: collection_model_static_wildcard_import
        sink(Paths.get("k"));
    }
}
