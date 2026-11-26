local tainted = { b: source() };
local extended = tainted { a: 'k' };
local overridden = tainted { b: 'k' };
{
  // ruleid: taint-jsonnet-object-extension
  base_supplies_field: sink(extended.b),
  // ok: taint-jsonnet-object-extension
  listed_field_overrides_base: sink(overridden.b),
}
