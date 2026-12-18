(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Work posted to a loop that leaves before running it: a lock handed to a
   waiter on that loop must go back to its queue. Needs other domains, hence
   OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let () =
  ignore (Unix.alarm 20);
  Sys.set_signal Sys.sigalrm
    (Sys.Signal_handle
       (fun _ ->
         prerr_endline "FAILED: hung waiting for a departed loop";
         Unix._exit 1));
  (* B queues a lock request, leaves its loop with the request still queued,
     and its domain ends a little later. A unlocks in between: the hand-over
     is posted to B's inbox, which B never drains. *)
  let m = Lwt_multicore.Mutex.create () in
  Lwt_main.run (Lwt_multicore.Mutex.lock m);
  let left_run = Atomic.make false and unlocked = Atomic.make false in
  let b =
    Domain.spawn (fun () ->
      Lwt_main.run
        (Lwt.async (fun () ->
           Lwt_multicore.Mutex.with_lock m (fun () -> Lwt.return_unit));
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
  check "a lock handed to a loop that left comes back"
    (not (Lwt_multicore.Mutex.is_locked m));
  let locked =
    Lwt_main.run
      (Lwt.pick
         [ Lwt.map (fun () -> true) (Lwt_multicore.Mutex.lock m)
         ; Lwt.map (fun () -> false) (Lwt_unix.sleep 2.) ])
  in
  check "and can be taken again" locked;
  if !failures > 0 then exit 1;
  print_endline "work posted to a departed loop: ok"
