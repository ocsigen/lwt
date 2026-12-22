(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* The service pattern, and workers: a call gets its answer as a local
   promise, an exception in the handler comes back as a rejection, [stop]
   answers what is in flight and refuses what comes after, and workers run
   work on other domains, as the work itself reports. Needs a second domain,
   hence OCaml 5. *)

open Lwt.Infix

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let () =
  (* A service holding state of its own: a counter no other domain touches. *)
  let svc =
    Lwt_multicore.Service.create
      ~init:(fun () -> Lwt.return (ref 0))
      (fun counter n ->
         counter := !counter + n;
         Lwt_unix.sleep 0.001 >>= fun () -> Lwt.return !counter)
  in
  let a = Lwt_main.run (Lwt_multicore.Service.call svc 5) in
  let b = Lwt_main.run (Lwt_multicore.Service.call svc 7) in
  check "calls are answered, in order, with the service's own state"
    (a = 5 && b = 12);
  (* Canceling a request while it is still queued skips running the handler. *)
  let gate = Lwt_multicore.Ivar.create () in
  let skipped_ran = Atomic.make false in
  let blocking =
    Lwt_multicore.Service.create
      ~init:(fun () -> Lwt.return_unit)
      (fun () tag ->
         if tag = `Block
         then Lwt_multicore.Ivar.await gate
         else (
           Atomic.set skipped_ran true;
           Lwt.return_unit))
  in
  let first = Lwt_multicore.Service.call blocking `Block in
  let second = Lwt_multicore.Service.call blocking `Skipped in
  Lwt.cancel second;
  Lwt_multicore.Ivar.resolve gate ();
  Lwt_main.run first;
  Lwt_main.run (Lwt_multicore.Service.stop blocking);
  check "a queued request canceled before starting does not run"
    (not (Atomic.get skipped_ran));
  (* max_concurrency > 1 serves requests concurrently on the service's loop. *)
  let both_in = Lwt_multicore.Ivar.create () in
  let arrived = Atomic.make 0 in
  let conc_res =
    Lwt_main.run
      (Lwt_multicore.Service.with_service ~max_concurrency:2
         ~init:(fun () -> Lwt.return_unit)
         (fun () x ->
            if Atomic.fetch_and_add arrived 1 = 1
            then Lwt_multicore.Ivar.resolve both_in ();
            Lwt_multicore.Ivar.await both_in >>= fun () -> Lwt.return (x * 10))
         (fun s ->
            Lwt.both
              (Lwt_multicore.Service.call s 1)
              (Lwt_multicore.Service.call s 2)))
  in
  check "max_concurrency > 1 serves requests concurrently" (conc_res = (10, 20));
  (* try_call, queue_length, is_stopped. *)
  let gate2 = Lwt_multicore.Ivar.create () in
  let started2 = Lwt_multicore.Ivar.create () in
  let cap1 =
    Lwt_multicore.Service.create ~capacity:1
      ~init:(fun () -> Lwt.return_unit)
      (fun () x ->
         ignore (Lwt_multicore.Ivar.try_resolve started2 ());
         Lwt_multicore.Ivar.await gate2 >>= fun () -> Lwt.return x)
  in
  check "service starts not stopped"
    (not (Lwt_multicore.Service.is_stopped cap1));
  let in_flight = Lwt_multicore.Service.call cap1 1 in
  Lwt_main.run (Lwt_multicore.Ivar.await started2);
  let queued =
    match Lwt_multicore.Service.try_call cap1 2 with
    | `Ok p -> Some p
    | `Full | `Stopped -> None
  in
  check "try_call succeeds when queue has room" (Option.is_some queued);
  check "queue_length reports 1 queued request"
    (Lwt_multicore.Service.queue_length cap1 = 1);
  check "try_call returns `Full when queue is full"
    (match Lwt_multicore.Service.try_call cap1 3 with
    | `Full -> true
    | `Ok _ | `Stopped -> false);
  Lwt_multicore.Ivar.resolve gate2 ();
  check "in_flight and queued calls succeed"
    (Lwt_main.run in_flight = 1 && Lwt_main.run (Option.get queued) = 2);
  Lwt_main.run (Lwt_multicore.Service.stop cap1);
  check "is_stopped is true after stop" (Lwt_multicore.Service.is_stopped cap1);
  check "try_call after stop returns `Stopped"
    (match Lwt_multicore.Service.try_call cap1 4 with
    | `Stopped -> true
    | `Ok _ | `Full -> false);
  (* An exception in the handler comes back as a rejection on this side. *)
  let failing =
    Lwt_multicore.Service.create
      ~init:(fun () -> Lwt.return_unit)
      (fun () () -> Lwt.fail Not_found)
  in
  check "a handler's exception arrives as a rejection"
    (match Lwt_main.run (Lwt_multicore.Service.call failing ()) with
    | _ -> false
    | exception Not_found -> true
    | exception _ -> false);
  Lwt_main.run (Lwt_multicore.Service.stop failing);
  (* Stop answers what is in flight, then refuses. *)
  let pending = Lwt_multicore.Service.call svc 1 in
  Lwt_main.run (Lwt_multicore.Service.stop svc);
  check "a call in flight was answered" (Lwt.state pending <> Lwt.Sleep);
  check "and a later call is refused"
    (match Lwt_main.run (Lwt_multicore.Service.call svc 1) with
    | _ -> false
    | exception Lwt_multicore.Stopped -> true
    | exception _ -> false);
  (* Workers run work on other domains, in parallel. *)
  let workers = Lwt_multicore.Workers.create ~domains:2 () in
  let us = (Domain.self () :> int) in
  let where =
    Lwt_main.run
      (Lwt_multicore.Workers.detach workers
         (fun () -> (Domain.self () :> int))
         ())
  in
  check "the work ran on another domain" (where <> us);
  (* Several pieces of work, all answered, results not mixed up. *)
  let results =
    Lwt_main.run
      (Lwt_list.map_p
         (fun i -> Lwt_multicore.Workers.detach workers (fun x -> x * x) i)
         [1; 2; 3; 4; 5; 6; 7; 8])
  in
  check "every piece of work came back with its own result"
    (results = [1; 4; 9; 16; 25; 36; 49; 64]);
  (* An exception on the worker becomes a rejection here. *)
  check "an exception on the worker arrives as a rejection"
    (match
       Lwt_main.run
         (Lwt_multicore.Workers.detach workers (fun () -> raise Exit) ())
     with
    | () -> false
    | exception Exit -> true
    | exception _ -> false);
  Lwt_main.run (Lwt_multicore.Workers.stop workers);
  check "with_workers runs and stops its workers"
    (Lwt_main.run
       (Lwt_multicore.Workers.with_workers ~domains:1 (fun p ->
          Lwt_multicore.Workers.detach p (fun x -> x + 1) 41))
    = 42);
  if !failures > 0 then exit 1;
  print_endline "service and workers: ok"
