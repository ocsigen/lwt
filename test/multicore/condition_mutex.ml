(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Condition.wait with its mutex, across domains, and Semaphore.with_acquire.
   Needs other domains, hence OCaml 5. *)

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
  let m = Mutex.create () and c = Condition.create () in
  let ready = ref false in
  let other = Loop.spawn () in
  (* This loop checks the flag and waits under the mutex. The other loop sets
     it and signals under the same mutex, so the signal cannot fall between
     the check and the wait. *)
  let waiter =
    Lwt.bind (Mutex.lock m) (fun () ->
      if !ready then Lwt.return 0 else Condition.wait ~mutex:m c)
  in
  let signaled =
    Loop.call (Loop.handle other) (fun () ->
      Mutex.with_lock m (fun () ->
        ready := true;
        Condition.signal c 42;
        Lwt.return_unit))
  in
  let got = outcome waiter in
  check "the waiter gets the signal or sees the flag" (got = Ok 42 || got = Ok 0);
  check "the waiter holds the mutex again" (Mutex.is_locked m);
  Mutex.unlock m;
  ignore (outcome signaled);
  Lwt_main.run (Loop.stop other);
  (* broadcast_exn wakes waiters with a rejection and still re-acquires the
     mutex. *)
  check "lock before broadcast_exn" (Mutex.try_lock m);
  let wait_exn = Condition.wait ~mutex:m c in
  Condition.broadcast_exn c Exit;
  check "broadcast_exn rejects the waiter" (outcome wait_exn = Error Exit);
  check "mutex is held after broadcast_exn" (Mutex.is_locked m);
  Mutex.unlock m;
  (* Canceling [Condition.wait] while it is re-acquiring its mutex must still
     re-acquire the mutex before finishing, so [Mutex.with_lock] does not
     unlock another holder's lock. *)
  check "lock before wait" (Mutex.try_lock m);
  let wait = Condition.wait ~mutex:m c in
  check "wait unlocked the mutex" (Mutex.try_lock m);
  Condition.signal c 99;
  (* [wait] received the signal and is now blocked re-acquiring [m]. *)
  Lwt.cancel wait;
  check "cancel during re-lock still waits for the mutex" (Lwt.is_sleeping wait);
  Mutex.unlock m;
  check "wait finishes once it holds the mutex" (outcome wait = Ok 99);
  check "mutex is held after wait" (Mutex.is_locked m);
  Mutex.unlock m;
  (* Deep same-domain mutex ping-pong must not stack overflow (uses
     Lwt.wakeup_later, not Lwt.wakeup). *)
  let ping_pong () =
    let rec contend n =
      if n = 0
      then Lwt.return_unit
      else
        Lwt.bind (Mutex.lock m) (fun () ->
          Mutex.unlock m;
          contend (n - 1))
    in
    Lwt.join [contend 200_000; contend 200_000]
  in
  check "deep same-domain mutex contention does not stack overflow"
    (outcome (ping_pong ()) = Ok ());
  let s = Semaphore.create 1 in
  let inside =
    outcome
      (Semaphore.with_acquire s (fun () -> Lwt.return (Semaphore.available s)))
  in
  check "with_acquire holds a unit" (inside = Ok 0);
  check "and gives it back" (Semaphore.available s = 1);
  ignore (outcome (Semaphore.with_acquire s (fun () -> Lwt.fail Exit)));
  check "even when the function fails" (Semaphore.available s = 1);
  if !failures > 0 then exit 1;
  print_endline "condition with a mutex, semaphore resource: ok"
