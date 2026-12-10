import com.example.Registry;
import com.example.Store;
import java.util.ArrayList;
import java.util.List;

class Names {}

class Base {
    protected List<String> Names = new ArrayList<>();
}

class Derived extends Base {
    void inheritedFieldObscuresType() {
        Names.add(source());
        // ruleid: collection_model_static_state
        sink(Names.get(0));
    }

    void inheritedFieldAtTaintedIndex() {
        int i = source();
        // ok: collection_model_static_state
        sink(Names.get(i));
    }
}

interface Constants {
    List<String> Store = new ArrayList<>();
}

class Implementing implements Constants {
    void interfaceConstantObscuresType() {
        Store.add(source());
        // ruleid: collection_model_static_state
        sink(Store.get(0));
    }
}

class Anonymous {
    Base anonymousSubclass() {
        return new Base() {
            void f() {
                Names.add(source());
                // ruleid: collection_model_static_state
                sink(Names.get(0));
            }
        };
    }
}

class Static {
    void staticState() {
        Registry.add(source());
        // ruleid: collection_model_static_state
        sink(Registry.get("k"));
    }

    void cleanStaticState() {
        Registry.add("constant");
        // ok: collection_model_static_state
        sink(Registry.get("k"));
    }
}
