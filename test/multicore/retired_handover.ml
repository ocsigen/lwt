(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A lock handed back when a loop is retired must skip the other waiters of
   that loop. Here a domain queues two lock requests and leaves its loop. The
   lock is handed to the first one, through the inbox, which is abandoned at
   retirement. The lock must not go to the second waiter, on the spot, on the
   dying domain: its critical section would start there and never end, and
   the lock would stay taken. Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. A handler would not run while the
   main domain is blocked in [Domain.join]. *)
let watchdog seconds = ignore (Unix.alarm seconds)

let () =
  watchdog 20;
  let m = Lwt_multicore.Mutex.create () in
  Lwt_main.run (Lwt_multicore.Mutex.lock m);
  let started = Atomic.make 0 in
  let left_run = Atomic.make false and unlocked = Atomic.make false in
  let b =
    Domain.spawn (fun () ->
      Lwt_main.run
        (for _ = 1 to 2 do
           Lwt.async (fun () ->
             Lwt_multicore.Mutex.with_lock m (fun () ->
               Atomic.incr started; Lwt.return_unit))
         done;
         Lwt.return_unit);
      Atomic.set left_run true;
      while not (Atomic.get unlocked) do
        Domain.cpu_relax ()
      done;
      Unix.sleepf 0.05)
  in
  while not (Atomic.get left_run) do
    Domain.cpu_relax ()
  done;
  Lwt_multicore.Mutex.unlock m;
  Atomic.set unlocked true;
  Domain.join b;
  check "no critical section starts on a retired loop" (Atomic.get started = 0);
  check "the lock comes back" (not (Lwt_multicore.Mutex.is_locked m));
  if !failures > 0 then exit 1;
  print_endline "a lock given back at retirement skips that loop: ok"
