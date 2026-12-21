(* Yoann Padioleau, Martin Jambon
 *
 * Copyright (C) 1998-2023 Yoann Padioleau
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file license.txt.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * license.txt for more details.
 *)
module Log = Log_process_limits.Log
module M = Memprof_limits

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(*****************************************************************************)
(* Entry points *)
(*****************************************************************************)

(* could be in Control section *)

(* Seconds on the monotonic clock: a step of the system clock does not move a
   deadline. *)
let now () : float = Int64.to_float (Mtime_clock.now_ns ()) *. 1e-9

(* A computation of [set_timeout]: its token is set once [deadline] passes. *)
type entry = { deadline : float; token : M.Token.t }

(* The timer of one domain. While [running], its thread sets the token of
   every entry whose deadline has passed, and it ends when no entry is left.
   A domain whose work is done has no entry, so its thread ends within
   [granularity_s], and [Domain.join], which waits for every thread of the
   domain, returns. [mutex] guards the mutable fields. *)
type timer = {
  mutex : Mutex.t;
  mutable entries : entry list;
  mutable running : bool;
}

(* The longest sleep of the timer thread between two checks of the
   deadlines. [Thread.delay] cannot be cut short, so a deadline added while
   the thread sleeps towards a later one waits for the next check. *)
let granularity_s : float = 0.1

(* Sets the token of every expired entry and returns how long to sleep before
   the next check, or None, after clearing [running], when no entry is left.
   Runs with [timer.mutex] held. *)
let check_deadlines (timer : timer) : float option =
  let current = now () in
  let expired, pending =
    List.partition (fun (entry : entry) -> entry.deadline <= current)
      timer.entries
  in
  List.iter (fun (entry : entry) -> M.Token.set entry.token) expired;
  timer.entries <- pending;
  match pending with
  | [] ->
      timer.running <- false;
      None
  | first :: rest ->
      let earliest =
        List.fold_left
          (fun (earliest : float) (entry : entry) ->
            Float.min earliest entry.deadline)
          first.deadline rest
      in
      Some (Float.min granularity_s (earliest -. current))

let rec run_timer (timer : timer) : unit =
  match Mutex.protect timer.mutex (fun () -> check_deadlines timer) with
  | None -> ()
  | Some sleep_s ->
      Thread.delay sleep_s;
      run_timer timer

(* The signals that do not report a fault of the thread that receives them.
   A signal the platform lacks is ignored by [Thread.sigmask]. *)
let asynchronous_signals : int list =
  Sys.
    [
      sigalrm; sigchld; sigcont; sighup; sigint; sigio; sigpipe; sigpoll;
      sigprof; sigquit; sigterm; sigtstp; sigttin; sigttou; sigurg; sigusr1;
      sigusr2; sigvtalrm; sigwinch; sigxcpu; sigxfsz;
    ]

(* The runtime runs the OCaml handler of a signal on the first thread that
   polls and does not block it. The timer thread blocks the asynchronous
   signals, so that a handler that raises, such as the one that ends a scan on
   SIGTERM, runs on a thread that does the work and not on the timer. A thread
   starts with the mask of the thread that creates it. Windows has no signal
   mask: there a Ctrl-C handler can still run on the timer thread and end
   it. *)
let create_thread_blocking_signals (body : unit -> unit) : Thread.t =
  if Sys.unix then
    let previous = Thread.sigmask Unix.SIG_BLOCK asynchronous_signals in
    Common.protect
      ~finally:(fun () ->
        ignore (Thread.sigmask Unix.SIG_SETMASK previous : int list))
      (fun () -> Thread.create body ())
  else Thread.create body ()

(* An exception that ends the thread, such as one a signal handler raises on
   Windows, would leave the entries without a thread: a new thread is started
   for those left. *)
let rec run_timer_thread (timer : timer) () : unit =
  try run_timer timer with
  | exn ->
      let e = Exception.catch exn in
      Mutex.protect timer.mutex (fun () ->
          timer.running <- false;
          match timer.entries with
          | [] -> ()
          | _ :: _ -> ensure_running timer);
      Exception.reraise e

(* Runs with [timer.mutex] held. *)
and ensure_running (timer : timer) : unit =
  if not timer.running then begin
    ignore
      (create_thread_blocking_signals (run_timer_thread timer) : Thread.t);
    timer.running <- true
  end

let timer_key : timer Domain.DLS.key =
  Domain.DLS.new_key (fun () ->
      { mutex = Mutex.create (); entries = []; running = false })

(* TODO: Limit by allocations. *)
let set_timeout (_caps : < Cap.time_limit >) ~(name : string)
    (max_duration : float) (f : unit -> 'a) : 'a option =
  let token = M.Token.create () in
  let entry = { deadline = now () +. max_duration; token } in
  (* Masked: an interrupt from an enclosing limit cannot leave the mutex
     locked or the entry registered. *)
  let register () : timer =
    let timer = Domain.DLS.get timer_key in
    Mutex.protect timer.mutex (fun () ->
        ensure_running timer;
        timer.entries <- entry :: timer.entries);
    timer
  in
  let unregister (timer : timer) : unit =
    Mutex.protect timer.mutex (fun () ->
        timer.entries <-
          List.filter
            (fun (other : entry) -> Eq.phys_not_equal other entry)
            timer.entries)
  in
  match
    M.Masking.with_resource ~acquire:register () ~release:unregister
      ~scope:(fun (_ : timer) -> M.limit_with_token ~token f)
  with
  | Ok res -> Some res
  | Error _exn -> 
      Log.warn (fun m -> m "%S timeout at %g s (we abort)" name max_duration);
      None
  | exception exn ->
      let e = Exception.catch exn in
      Log.err (fun m -> m "exn while in set_timeout");
      Exception.reraise e

let set_timeout_opt ~(name : string)
    (time_limit : (float * < Cap.time_limit >) option) (f : unit -> 'a) :
    'a option =
  match time_limit with
  | None -> Some (f ())
  | Some (x, caps) -> set_timeout caps ~name x f

(* The tasks of a rule now running, the time their current busy period
   began, and the length of the busy periods that ended. *)
type usage = { running : int; busy_since : float; used : float }

type shared_limit = { limit : float; usage : usage Atomic.t }

let create_shared_limit (limit : float) : shared_limit =
  { limit; usage = Atomic.make { running = 0; busy_since = 0.; used = 0. } }

let rec update (cell : 'a Atomic.t) (f : 'a -> 'a * 'b) : 'b =
  let old = Atomic.get cell in
  let next, result = f old in
  if Atomic.compare_and_set cell old next then result else update cell f

(* The length of the union of the running intervals up to [now]. *)
let used_at (now : float) (u : usage) : float =
  if u.running > 0 then u.used +. (now -. u.busy_since) else u.used

(* A task started at [s] with [r = limit - used s] stops by [s + r]: while
   tasks run, [used] grows at wall-clock rate, so the union of the running
   intervals stays within [limit], up to the delay of the timer's wake-up
   that crosses the deadline and the time to the task's next sampled
   allocation. *)
let with_shared_limit (caps : < Cap.time_limit >) ~(name : string)
    (shared : shared_limit) (f : unit -> 'a) : 'a option =
  let remaining =
    update shared.usage (fun (u : usage) ->
        let now = now () in
        let remaining = shared.limit -. used_at now u in
        if remaining <= 0. then (u, remaining)
        else
          ( { u with
              running = u.running + 1;
              busy_since = (if Int.equal u.running 0 then now else u.busy_since);
            },
            remaining ))
  in
  if remaining <= 0. then None
  else
    Fun.protect
      ~finally:(fun () ->
        update shared.usage (fun (u : usage) ->
            let now = now () in
            let running = u.running - 1 in
            ( (if Int.equal running 0 then
                 { running; busy_since = 0.; used = u.used +. (now -. u.busy_since) }
               else { u with running }),
              () )))
      (fun () ->
        (* The task may have waited since it was admitted: its timer gets the
           time left now. *)
        let remaining =
          shared.limit -. used_at (now ()) (Atomic.get shared.usage)
        in
        if remaining <= 0. then None else set_timeout caps ~name remaining f)
