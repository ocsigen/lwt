(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Workers take jobs from one queue: a short job does not wait behind a long
   one while another worker is free. After shutdown, detach is rejected with
   Stopped. Needs other domains, hence OCaml 5. *)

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
  let workers = Workers.create ~domains:2 () in
  let long = Workers.detach workers (fun () -> Unix.sleepf 1.) () in
  Lwt_main.run (Lwt_unix.sleep 0.05);
  let t0 = Unix.gettimeofday () in
  Lwt_main.run (Workers.detach workers (fun () -> ()) ());
  check "a short job does not wait behind a long one"
    (Unix.gettimeofday () -. t0 < 0.5);
  Lwt_main.run long;
  Lwt_main.run (Workers.stop workers);
  check "is_stopped is true after stop" (Workers.is_stopped workers);
  check "detach after stop is rejected with Stopped"
    (outcome (Workers.detach workers (fun () -> ()) ()) = Error Stopped);
  (* try_detach, queue_length, and canceling a job while queued. *)
  let workers = Workers.create ~capacity:1 ~domains:1 () in
  check "workers starts not stopped" (not (Workers.is_stopped workers));
  let started = Atomic.make false
  and release = Atomic.make false
  and skipped_ran = Atomic.make false in
  let first =
    Workers.detach workers
      (fun () ->
         Atomic.set started true;
         while not (Atomic.get release) do
           Domain.cpu_relax ()
         done)
      ()
  in
  while not (Atomic.get started) do
    Domain.cpu_relax ()
  done;
  let second =
    match
      Workers.try_detach workers (fun () -> Atomic.set skipped_ran true) ()
    with
    | `Ok p -> Some p
    | `Full | `Stopped -> None
  in
  check "try_detach succeeds when queue has room" (Option.is_some second);
  check "queue_length reports 1 queued job" (Workers.queue_length workers = 1);
  check "try_detach returns `Full when queue is full"
    (match Workers.try_detach workers (fun () -> ()) () with
    | `Full -> true
    | `Ok _ | `Stopped -> false);
  Lwt.cancel (Option.get second);
  Atomic.set release true;
  Lwt_main.run first;
  Lwt_main.run (Workers.stop workers);
  check "a queued job canceled before starting does not run"
    (not (Atomic.get skipped_ran));
  check "try_detach after stop returns `Stopped"
    (match Workers.try_detach workers (fun () -> ()) () with
    | `Stopped -> true
    | `Ok _ | `Full -> false);
  (* A fatal exception kills its worker. When all workers are dead, the calls
     still queued and later calls are rejected with Stopped, and stop rejects
     with the fatal exception. Hold the worker inside the fatal job until
     [queued] is definitely sitting in the queue so [q_kill] is exercised. *)
  let workers = Workers.create ~domains:1 () in
  let fatal_started = Atomic.make false and fatal_go = Atomic.make false in
  let fatal =
    Workers.detach workers
      (fun () ->
         Atomic.set fatal_started true;
         while not (Atomic.get fatal_go) do
           Domain.cpu_relax ()
         done;
         raise Stack_overflow)
      ()
  in
  while not (Atomic.get fatal_started) do
    Domain.cpu_relax ()
  done;
  let queued = Workers.detach workers (fun () -> ()) () in
  check "queued job is waiting in the queue" (Workers.queue_length workers = 1);
  Atomic.set fatal_go true;
  check "a fatal exception rejects its detach"
    (outcome fatal = Error Stack_overflow);
  check "a queued detach on dead workers rejects with Stopped"
    (outcome queued = Error Stopped);
  check "a later detach on dead workers rejects with Stopped"
    (outcome (Workers.detach workers (fun () -> ()) ()) = Error Stopped);
  check "stop rejects with the fatal exception"
    (outcome (Workers.stop workers) = Error Stack_overflow);
  (* With two workers, one dying fatally leaves the other running to serve
     later jobs, and stop still rejects with the fatal exception. *)
  let workers = Workers.create ~domains:2 () in
  let die = Workers.detach workers (fun () -> raise Stack_overflow) () in
  check "fatal job on one of two workers rejects with Stack_overflow"
    (outcome die = Error Stack_overflow);
  check "surviving worker still serves jobs"
    (outcome (Workers.detach workers (fun x -> x + 1) 41) = Ok 42);
  check "stop on partially dead workers rejects with Stack_overflow"
    (outcome (Workers.stop workers) = Error Stack_overflow);
  (* Calling Service.call and Workers.detach from a retired loop must reject
     with Loop_retired without running the handler or job. *)
  let svc_ran = Atomic.make false and wrk_ran = Atomic.make false in
  let svc =
    Service.create
      ~init:(fun () -> Lwt.return_unit)
      (fun () () -> Atomic.set svc_ran true; Lwt.return_unit)
  in
  let workers = Workers.create ~domains:1 () in
  let svc_res = Atomic.make `None and wrk_res = Atomic.make `None in
  let d =
    Domain.spawn (fun () ->
      Domain.at_exit (fun () ->
        Atomic.set svc_res
          (match Lwt_main.run (Service.call svc ()) with
          | () -> `Ok
          | exception Loop_retired -> `Retired
          | exception _ -> `Other);
        Atomic.set wrk_res
          (match
             Lwt_main.run
               (Workers.detach workers (fun () -> Atomic.set wrk_ran true) ())
           with
          | () -> `Ok
          | exception Loop_retired -> `Retired
          | exception _ -> `Other));
      Lwt_main.run Lwt.return_unit)
  in
  Domain.join d;
  Lwt_main.run (Service.stop svc);
  Lwt_main.run (Workers.stop workers);
  check "Service.call on a retired loop rejects without running handler"
    (Atomic.get svc_res = `Retired && not (Atomic.get svc_ran));
  check "Workers.detach on a retired loop rejects without running job"
    (Atomic.get wrk_res = `Retired && not (Atomic.get wrk_ran));
  if !failures > 0 then exit 1;
  print_endline "workers share one queue: ok"
