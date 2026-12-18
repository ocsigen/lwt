(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [call] runs a function on another loop and gives back the outcome of its
   promise. Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let wait_for flag =
  while not (Atomic.get flag) do
    Domain.cpu_relax ()
  done

let rec take slot =
  match Atomic.get slot with
  | Some v -> v
  | None -> Domain.cpu_relax (); take slot

(* A domain that hands out its loop, then runs it until [released] is set.
   [started] lets the caller hold the loop back before it runs. With
   [~run:false] the domain ends there, without running its loop. *)
let spawn_loop ?(started = Atomic.make true) ?(run = true) released =
  let handle = Atomic.make None in
  let d =
    Domain.spawn (fun () ->
      Atomic.set handle (Some (Lwt_multicore.Loop.self ()));
      wait_for started;
      let rec until_released () =
        if Atomic.get released
        then Lwt.return_unit
        else Lwt.bind (Lwt_unix.sleep 0.001) until_released
      in
      if run then Lwt_main.run (until_released ()))
  in
  take handle, d

let outcome p =
  Lwt_main.run
    (Lwt.catch
       (fun () -> Lwt.map (fun v -> Ok v) p)
       (fun e -> Lwt.return (Error e)))

let values () =
  let released = Atomic.make false in
  let loop, d = spawn_loop released in
  check "the value comes back"
    (outcome (Lwt_multicore.Loop.call loop (fun () -> Lwt.return 42)) = Ok 42);
  check "an exception raised by f becomes a rejection"
    (outcome (Lwt_multicore.Loop.call loop (fun () -> failwith "f"))
    = Error (Failure "f"));
  check "a rejected promise comes back rejected"
    (outcome (Lwt_multicore.Loop.call loop (fun () -> Lwt.fail Exit))
    = Error Exit);
  let here = Domain.self () in
  check "f runs on the target loop's domain, not ours"
    (outcome
       (Lwt_multicore.Loop.call loop (fun () ->
          Lwt.return (Domain.self () = here)))
    = Ok false);
  let local_pending, _ = Lwt.wait () in
  check "returning a foreign pending promise rejects with Domain_crossing"
    (outcome (Lwt_multicore.Loop.call loop (fun () -> local_pending))
    = Error Lwt.Domain_crossing);
  check "and leaves the target loop working"
    (outcome (Lwt_multicore.Loop.call loop (fun () -> Lwt.return 99)) = Ok 99);
  Atomic.set released true;
  Domain.join d;
  check "calling a loop whose domain has ended is rejected with Loop_retired"
    (outcome (Lwt_multicore.Loop.call loop (fun () -> Lwt.return_unit))
    = Error Lwt_multicore.Loop_retired)

(* The target leaves while the promise of [f] is pending. A second call, served
   after the first (same sender, same order), shows that [f] has run. *)
let target_leaves () =
  let released = Atomic.make false in
  let loop, d = spawn_loop released in
  let pending = Lwt_multicore.Loop.call loop (fun () -> fst (Lwt.wait ())) in
  ignore (outcome (Lwt_multicore.Loop.call loop (fun () -> Lwt.return_unit)));
  Atomic.set released true;
  Domain.join d;
  check "a call pending when its target leaves is rejected"
    (outcome pending = Error Lwt_multicore.Loop_retired)

(* Canceling the local promise cancels the promise of [f] over there. *)
let cancel_propagates () =
  let released = Atomic.make false and canceled = Atomic.make false in
  let loop, d = spawn_loop released in
  let mine =
    Lwt_multicore.Loop.call loop (fun () ->
      let p, _ = Lwt.task () in
      Lwt.on_cancel p (fun () -> Atomic.set canceled true);
      p)
  in
  ignore (outcome (Lwt_multicore.Loop.call loop (fun () -> Lwt.return_unit)));
  Lwt.cancel mine;
  check "the local promise is canceled" (outcome mine = Error Lwt.Canceled);
  ignore (outcome (Lwt_multicore.Loop.call loop (fun () -> Lwt.return_unit)));
  check "the promise of f is canceled on its loop" (Atomic.get canceled);
  Atomic.set released true;
  Domain.join d

(* Canceled before the target runs it: [f] does not run. *)
let cancel_before_running () =
  let released = Atomic.make false
  and started = Atomic.make false
  and ran = Atomic.make false in
  let loop, d = spawn_loop ~started released in
  let mine =
    Lwt_multicore.Loop.call loop (fun () ->
      Atomic.set ran true; Lwt.return_unit)
  in
  Lwt.cancel mine;
  Atomic.set started true;
  ignore (outcome (Lwt_multicore.Loop.call loop (fun () -> Lwt.return_unit)));
  check "f canceled before it runs does not run" (not (Atomic.get ran));
  Atomic.set released true;
  Domain.join d

(* The target ends without running the call: it is rejected. *)
let target_leaves_before_running () =
  let started = Atomic.make false in
  let loop, d = spawn_loop ~started ~run:false (Atomic.make false) in
  let mine = Lwt_multicore.Loop.call loop (fun () -> Lwt.return_unit) in
  Atomic.set started true;
  Domain.join d;
  check "a call its target never runs is rejected"
    (outcome mine = Error Lwt_multicore.Loop_retired)

(* A runtime exception from [f] ends the target loop, but is answered first. *)
let runtime_exception () =
  let loop, d = spawn_loop (Atomic.make false) in
  let mine = Lwt_multicore.Loop.call loop (fun () -> raise Out_of_memory) in
  check "a runtime exception from f is answered"
    (outcome mine = Error Out_of_memory);
  check "and ends the target loop"
    (match Domain.join d with () -> false | exception Out_of_memory -> true)

(* A call from a loop run after the retirement, in a [Domain.at_exit]
   callback: the answer could not come back, so it is rejected at once. *)
let from_retired_loop () =
  let main = Lwt_multicore.Loop.self () in
  let result = Atomic.make `None in
  Domain.join
    (Domain.spawn (fun () ->
       (* Registered before Lwt is used here, so it runs after the
          retirement. *)
       Domain.at_exit (fun () ->
         Atomic.set result
           (match
              Lwt_main.run
                (Lwt_multicore.Loop.call main (fun () -> Lwt.return_unit))
            with
           | () -> `Answered
           | exception Lwt_multicore.Loop_retired -> `Retired
           | exception _ -> `Other));
       Lwt_main.run Lwt.return_unit));
  check "a call from a retired loop is rejected with Loop_retired"
    (Atomic.get result = `Retired)

let own_loop () =
  check "a call to our own loop"
    (Lwt_main.run
       (Lwt_multicore.Loop.call (Lwt_multicore.Loop.self ()) (fun () ->
          Lwt.return 7))
    = 7)

let () =
  ignore (Unix.alarm 20);
  Sys.set_signal Sys.sigalrm
    (Sys.Signal_handle
       (fun _ ->
         prerr_endline "FAILED: hung waiting for a call";
         Unix._exit 1));
  values ();
  target_leaves ();
  cancel_propagates ();
  cancel_before_running ();
  target_leaves_before_running ();
  runtime_exception ();
  own_loop ();
  from_retired_loop ();
  if !failures > 0 then exit 1;
  print_endline "call: f runs over there, the outcome comes back: ok"
