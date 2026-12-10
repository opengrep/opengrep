import java.nio.file.Paths;
import java.util.Map;

class C {
  void fieldObscuresType() {
    Object p = Paths.get(source());
    // ok: collection_model_field_declared_later
    sink(p);
  }

  Map Paths;
}
