(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A resource handed by another domain to a waiter of a loop that is not
   running waits for that loop: it moves on when the loop runs again, or when
   the wait is canceled. Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)
let on_other_domain f = Domain.join (Domain.spawn f)

let () =
  watchdog 20;
  let open Lwt_multicore in
  (* A lock request left pending by a loop that has stopped running. *)
  let m = Mutex.create () in
  check "locked" (Mutex.try_lock m);
  let p = Mutex.lock m in
  check "the request waits" (Lwt.is_sleeping p);
  on_other_domain (fun () -> Mutex.unlock m);
  check "the lock waits for the loop that is not running"
    (on_other_domain (fun () -> not (Mutex.try_lock m)));
  Lwt_main.run p;
  check "the loop takes it when it runs again" (Mutex.is_locked m);
  Mutex.unlock m;
  check "and passes it on" (on_other_domain (fun () -> Mutex.try_lock m));
  (* Canceling the request gives the lock back, without running the loop. *)
  let p = Mutex.lock m in
  on_other_domain (fun () -> Mutex.unlock m);
  Lwt.cancel p;
  check "a canceled request gives the lock back"
    (on_other_domain (fun () -> Mutex.try_lock m));
  Lwt_main.run (Lwt.pause ());
  check "the late wake-up does not take it" (Mutex.is_locked m);
  Mutex.unlock m;
  check "the mutex is free" (not (Mutex.is_locked m));
  (* The same for a unit of a semaphore. *)
  let s = Semaphore.create 0 in
  let p = Semaphore.acquire s in
  on_other_domain (fun () -> Semaphore.release s);
  check "the unit waits for the loop" (Semaphore.available s = 0);
  Lwt.cancel p;
  check "a canceled request gives the unit back" (Semaphore.available s = 1);
  (* The same for an item of a channel. *)
  let ch = Channel.create ~capacity:1 in
  let p = Channel.take ch in
  on_other_domain (fun () -> ignore (Channel.try_push ch 1));
  check "the item waits for the loop"
    (on_other_domain (fun () -> Channel.try_take ch = `Empty));
  Lwt.cancel p;
  check "a canceled take gives the item back"
    (on_other_domain (fun () -> Channel.try_take ch = `Item 1));
  if !failures > 0 then exit 1;
  print_endline "a loop that is not running: ok"
