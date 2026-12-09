module M = A.B

let f () =
  (* ok: imported-qualifier-binds-last *)
  (* ruleid: imported-qualifier-binds-qualifier *)
  M.command ()
