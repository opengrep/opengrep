import com.example.registry

object Store : ArrayList<String>()

class Holder {
    companion object : ArrayList<String>()
}

fun importedProperty() {
    registry.add(source())
    // ruleid: collection_model_value_receiver
    sink(registry.first())
}

fun objectDeclaration() {
    Store.add(source())
    // ruleid: collection_model_value_receiver
    sink(Store.first())
}

fun companionObject() {
    Holder.add(source())
    // ruleid: collection_model_value_receiver
    sink(Holder.first())
}

fun cleanObject() {
    Store.add("constant")
    // ok: collection_model_value_receiver
    sink(Store.first())
}
