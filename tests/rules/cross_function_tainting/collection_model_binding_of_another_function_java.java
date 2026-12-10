import java.nio.file.Path;
import java.nio.file.Paths;

class C {
  void importedType() {
    Path p = Paths.get(source());
    // ruleid: collection_model_binding_of_another_function
    sink(p);
  }

  void parameter(String Paths) {
  }

  void local() {
    String Paths = "";
  }

  void localInScope() {
    Map Paths = new HashMap();
    Object p = Paths.get(source());
    // ok: collection_model_binding_of_another_function
    sink(p);
  }
}

class D {
  void importedType() {
    Path p = Paths.get(source());
    // ruleid: collection_model_binding_of_another_function
    sink(p);
  }

  void Paths() {
  }
}
