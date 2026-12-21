(* Opengrep authors
 *
 * Copyright (C) 2026 Opengrep authors
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file LICENSE.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * LICENSE for more details.
 *)

type t = { label : string; nanoseconds : int Atomic.t }

let create (label : string) : t =
  { label; nanoseconds = Atomic.make_contended 0 }

let time (accumulator : t) (f : unit -> 'a) : 'a =
  let res, secs = Common.with_time f in
  ignore
    (Atomic.fetch_and_add accumulator.nanoseconds (Float.to_int (secs *. 1e9)));
  res

let report (accumulators : t list) : (string * float) list =
  accumulators
  |> List.map (fun (accumulator : t) ->
         ( accumulator.label,
           Float.of_int (Atomic.get accumulator.nanoseconds) *. 1e-9 ))
  |> List.sort (fun (_, a) (_, b) -> Float.compare b a)
