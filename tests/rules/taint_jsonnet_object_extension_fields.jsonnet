local tainted_field = { a: 'k' } { a: source() };
local clean_field = { a: source() } { a: 'k' };
local base = { b: source() };
local added_to_field = base { b+: 'k' };
local with_assertion = base { assert true, c: 1 };
{
  // ruleid: taint-jsonnet-object-extension-fields
  field_of_the_extension: sink(tainted_field.a),
  // ok: taint-jsonnet-object-extension-fields
  field_of_the_base_is_overridden: sink(clean_field.a),
  // ruleid: taint-jsonnet-object-extension-fields
  field_added_to_the_base: sink(added_to_field.b),
  // ruleid: taint-jsonnet-object-extension-fields
  base_field_beside_an_assertion: sink(with_assertion.b),
}
