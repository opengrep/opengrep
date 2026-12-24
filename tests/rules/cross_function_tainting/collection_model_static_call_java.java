import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import static java.nio.file.Paths.get;
import static store.Store.ITEMS;

class Resolver extends BaseResolver {}

class C {
  void importedType() {
    String name = source();
    Path p = Paths.get(name);
    // ruleid: collection_model_static_call
    sink(p);
  }

  void importedTypeOfAConstant() {
    Path p = Paths.get("constant");
    // ok: collection_model_static_call
    sink(p);
  }

  void qualifiedType() {
    String name = source();
    Path p = java.nio.file.Paths.get(name);
    // ruleid: collection_model_static_call
    sink(p);
  }

  void typeOfTheFile() {
    String name = source();
    // ruleid: collection_model_static_call
    sink(Resolver.get(name));
  }

  void staticImportedMethod() {
    String name = source();
    Path p = get(name);
    // ruleid: collection_model_static_call
    sink(p);
  }

  void collectionRead(List<String> xs) {
    xs.add(source());
    // ruleid: collection_model_static_call
    sink(xs.get(0));
  }

  void collectionReadAtTaintedIndex(List<String> xs) {
    int i = source();
    // ok: collection_model_static_call
    sink(xs.get(i));
  }

  void staticImportedCollection() {
    ITEMS.add(source());
    // ruleid: collection_model_static_call
    sink(ITEMS.get(0));
  }

  void staticImportedCollectionAtTaintedIndex() {
    int i = source();
    // ok: collection_model_static_call
    sink(ITEMS.get(i));
  }
}
