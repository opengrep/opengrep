(* Wall-clock accumulators for parts of the taint dataflow, summed across
   every call and every domain.  [Interfile_dispatch] logs [report] with the
   interfile phase timings. *)
let eager_lambda_signature_extraction =
  Time_accumulator.create "eager lambda signature extraction"

let main_dataflow_pass = Time_accumulator.create "main dataflow pass"

let report () : string =
  Time_accumulator.report
    [ eager_lambda_signature_extraction; main_dataflow_pass ]
  |> List.map (fun (label, secs) -> Printf.sprintf "%s %.1fs" label secs)
  |> String.concat ", "
