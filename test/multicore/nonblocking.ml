(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* The functions that do not wait: Mutex.try_lock and is_empty,
   Semaphore.try_acquire, Channel.try_push and try_take. A domain without
   a loop can use them. Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)

let outcome p =
  Lwt_main.run
    (Lwt.catch
       (fun () -> Lwt.map (fun v -> Ok v) p)
       (fun e -> Lwt.return (Error e)))

let () =
  watchdog 20;
  let open Lwt_multicore in
  let m = Mutex.create () in
  check "try_lock takes a free mutex" (Mutex.try_lock m);
  check "try_lock fails on a taken one" (not (Mutex.try_lock m));
  check "nobody waits" (Mutex.is_empty m);
  let waiting = Mutex.lock m in
  check "a loop waits" (not (Mutex.is_empty m));
  Mutex.unlock m;
  Lwt_main.run waiting;
  Mutex.unlock m;
  let s = Semaphore.create 1 in
  check "try_acquire takes a free unit" (Semaphore.try_acquire s);
  check "try_acquire fails when none is free" (not (Semaphore.try_acquire s));
  Semaphore.release s;
  check "the unit is back" (Semaphore.available s = 1);
  let c = Channel.create ~capacity:1 in
  check "try_push adds an item" (Channel.try_push c 1 = `Ok);
  check "try_push reports Full when the channel is full"
    (Channel.try_push c 2 = `Full);
  check "try_take takes it" (Channel.try_take c = `Item 1);
  check "try_take on an empty open channel" (Channel.try_take c = `Empty);
  Channel.close c;
  check "try_push reports Closed on a closed channel"
    (Channel.try_push c 3 = `Closed);
  check "try_take reports Closed on a closed empty channel"
    (Channel.try_take c = `Closed);
  (* Buffered items can still be taken after close before Closed is reported. *)
  let c = Channel.create ~capacity:1 in
  check "try_push before close" (Channel.try_push c 9 = `Ok);
  Channel.close c;
  check "try_take drains buffered item after close"
    (Channel.try_take c = `Item 9);
  check "try_take reports Closed once drained" (Channel.try_take c = `Closed);
  (* A domain without a loop hands an item to a consumer of this loop. *)
  let c = Channel.create ~capacity:1 in
  let taken = Channel.take c in
  let pushed = Domain.join (Domain.spawn (fun () -> Channel.try_push c 7)) in
  check "a domain without a loop pushes" (pushed = `Ok);
  check "the consumer gets the item" (outcome taken = Ok (Some 7));
  if !failures > 0 then exit 1;
  print_endline "functions that do not wait: ok"
