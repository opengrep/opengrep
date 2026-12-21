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

(* The worker domains share the table of [Taint_timing]: a mutex that stays
   locked after an interrupted update blocks every other domain. *)

module Memprof = Memprof_limits.Memprof

exception Interrupted

(* Runs [f] and raises [Interrupted] from the first allocation made while
   [Taint_timing.mutex] is locked. [Time_limit] and [Memory_limit] raise in
   the same way, from the callback of a sampled allocation; here every
   allocation is sampled. *)
let is_interrupted (f : unit -> unit) : bool =
  let raised = Atomic.make false in
  let callback (_ : Gc.Memprof.allocation) : unit option =
    if Atomic.get raised then None
    else if Mutex.try_lock Taint_timing.mutex then (
      Mutex.unlock Taint_timing.mutex;
      None)
    else (
      Atomic.set raised true;
      raise Interrupted)
  in
  let profile =
    Memprof.start ~sampling_rate:1. ~callstack_size:0
      {
        Gc.Memprof.null_tracker with
        alloc_minor = callback;
        alloc_major = callback;
      }
  in
  Common.protect
    ~finally:(fun () ->
      Memprof.stop ();
      Memprof.discard profile)
    (fun () ->
      match f () with
      | () -> false
      | exception Interrupted -> true)

let check_unlocked (f : unit -> unit) : unit =
  Alcotest.(check bool)
    "an allocation under the mutex is interrupted" true
    (is_interrupted f);
  let unlocked = Mutex.try_lock Taint_timing.mutex in
  (* The other tests of this process use the mutex too. *)
  Mutex.unlock Taint_timing.mutex;
  Alcotest.(check bool) "the mutex is unlocked afterwards" true unlocked

let test_taint_accum () =
  check_unlocked (fun () -> Taint_timing.accum "test" ignore)

let test_taint_report () =
  Taint_timing.accum "test" ignore;
  check_unlocked (fun () -> ignore (Taint_timing.report ()))

let tests () =
  Testo.categorize "taint timing"
    [
      Testo.create "an interrupted Taint_timing.accum unlocks its mutex"
        test_taint_accum;
      Testo.create "an interrupted Taint_timing.report unlocks its mutex"
        test_taint_report;
    ]
