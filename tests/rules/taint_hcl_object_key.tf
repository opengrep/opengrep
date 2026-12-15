locals {
  # ruleid: taint-hcl-object-key
  string_key = sink({ "k" = source() })
  # ruleid: taint-hcl-object-key
  expression_key = sink({ (var.k) = source() })
  # ok: taint-hcl-object-key
  clean = sink({ "k" = "clean" })
}
