(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A holder and a waiter canceled by one [Lwt.cancel]. Lwt rejects both
   promises before it runs any callback, so the release of the holder serves
   a waiter whose promise is already rejected. What it was served must go
   back, not be lost. Needs OCaml 5 for the library, though it uses one
   domain. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* [make ()] gives a holder, which releases when it is canceled, and a
   waiter, which waits for what the holder has. Both orders are tried, since
   the order of the callbacks depends on it. *)
let cancel_together make =
  List.iter
    (fun holder_first ->
       let holder, waiter = make () in
       let waiter = Lwt.map ignore waiter in
       Lwt.cancel
         (Lwt.join
            (if holder_first then [holder; waiter] else [waiter; holder]));
       check "the waiter is canceled" (Lwt.state waiter = Lwt.Fail Lwt.Canceled))
    [true; false]

let () =
  ignore (Unix.alarm 20);
  let open Lwt_multicore in
  let m = Mutex.create () in
  cancel_together (fun () ->
    assert (Mutex.try_lock m);
    let holder, _ = Lwt.task () in
    Lwt.on_cancel holder (fun () -> Mutex.unlock m);
    holder, Mutex.lock m);
  check "the mutex is free" (not (Mutex.is_locked m));
  let s = Semaphore.create 1 in
  cancel_together (fun () ->
    assert (Semaphore.try_acquire s);
    let holder, _ = Lwt.task () in
    Lwt.on_cancel holder (fun () -> Semaphore.release s);
    holder, Semaphore.acquire s);
  check "the semaphore unit is back" (Semaphore.available s = 1);
  if !failures > 0 then exit 1;
  print_endline "a holder and a waiter canceled together: ok"
