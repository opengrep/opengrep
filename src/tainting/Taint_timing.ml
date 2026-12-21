(* Wall-clock accumulators for parts of the taint dataflow, summed across
   every call and every domain.  [Interfile_dispatch] logs [report] with the
   interfile phase timings. *)
let secs : (string, float) Hashtbl.t = Hashtbl.create 8
let mutex = Mutex.create ()

(* [Time_limit] and [Memory_limit] raise from an allocation, and the table
   update allocates: [Mutex.protect] unlocks the mutex in that case too. *)
let accum (name : string) (f : unit -> 'a) : 'a =
  let res, t = Common.with_time f in
  Mutex.protect mutex (fun () ->
      let prev = Option.value (Hashtbl.find_opt secs name) ~default:0. in
      Hashtbl.replace secs name (prev +. t));
  res

let report () : string =
  Mutex.protect mutex (fun () ->
      Hashtbl.fold (fun k v acc -> (k, v) :: acc) secs [])
  |> List.sort (fun (_, a) (_, b) -> compare b a)
  |> List.map (fun (k, v) -> Printf.sprintf "%s %.1fs" k v)
  |> String.concat ", "
