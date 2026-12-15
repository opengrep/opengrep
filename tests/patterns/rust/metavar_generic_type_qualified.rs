// A metavariable with type arguments matches a qualified name, as a
// metavariable without them does.
// ERROR:
fn qualified(p: &mir::Place<u8>) {}

// ERROR:
fn unqualified(p: &Place<u8>) {}

fn no_arguments(p: &mir::Place) {}
