(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [adopt] needs no setup: every loop registers when it starts, work for a loop
   that has not started yet waits for it, and an adoption whose owner leaves
   before resolving the promise is rejected. Needs other domains, hence
   OCaml 5. *)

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

(* A promise created on the main domain, as a library would at load time. The
   main domain does not use [Lwt_multicore] itself, and starts its loop only
   after the other domain has called [adopt]. *)
let library_promise, library_resolver = Lwt.wait ()

let adopt_before_the_owner_starts () =
  let adopted = Atomic.make false in
  let worker =
    Domain.spawn (fun () ->
      let mine = Lwt_multicore.adopt library_promise in
      Atomic.set adopted true; Lwt_main.run mine)
  in
  wait_for adopted;
  (* The short sleep lets the loop run the request that waited for it. *)
  Lwt_main.run
    (Lwt.map (fun () -> Lwt.wakeup library_resolver 42) (Lwt_unix.sleep 0.02));
  check "adopted before the owner's loop started" (Domain.join worker = 42)

(* The owner attaches the callback, then leaves its loop and ends with the
   promise still pending: the adoption is rejected. The promise is resolved
   after that, by a [Domain.at_exit] callback, which must change nothing. A
   second adoption, of a promise the owner resolves at once, shows that the
   owner has run the first request (same sender, same order). *)
let owner_leaves_after_attaching () =
  let handed = Atomic.make None
  and adopted = Atomic.make false
  and released = Atomic.make false in
  let owner =
    Domain.spawn (fun () ->
      let p, u = Lwt.wait () in
      (* Added before Lwt's own, so it runs after the loop is retired. *)
      Domain.at_exit (fun () -> Lwt.wakeup u ());
      let probe, probe_resolver = Lwt.wait () in
      Atomic.set handed (Some (p, probe));
      wait_for adopted;
      let rec until_released () =
        if Atomic.get released
        then Lwt.return_unit
        else Lwt.bind (Lwt_unix.sleep 0.001) until_released
      in
      Lwt_main.run
        (Lwt.wakeup probe_resolver ();
         until_released ()))
  in
  let p, probe = take handed in
  let mine = Lwt_multicore.adopt p in
  let probed = Lwt_multicore.adopt probe in
  Atomic.set adopted true;
  Lwt_main.run probed;
  Atomic.set released true;
  Domain.join owner;
  check "an adoption is rejected when its owner leaves"
    (match Lwt_main.run mine with
    | () -> false
    | exception Lwt_multicore.Loop_retired -> true
    | exception _ -> false)

(* An owner that never runs a loop: the adoption waits, without an
   exception. *)
let owner_without_a_loop () =
  let handed = Atomic.make None and done_ = Atomic.make false in
  let owner =
    Domain.spawn (fun () ->
      let p, _ = Lwt.wait () in
      Atomic.set handed (Some (p : int Lwt.t));
      wait_for done_)
  in
  let outcome =
    match Lwt_multicore.adopt (take handed) with
    | mine ->
        Lwt_main.run
          (Lwt.pick
             [ Lwt.map (fun _ -> `Resolved) mine
             ; Lwt.map (fun () -> `Still_waiting) (Lwt_unix.sleep 0.05) ])
    | exception _ -> `Raised
  in
  Atomic.set done_ true;
  Domain.join owner;
  check "an owner without a loop leaves the adoption waiting"
    (outcome = `Still_waiting)

(* An adoption posted between two runs of the owner's loop is served by the
   second one. *)
let between_two_runs () =
  let handed = Atomic.make None and adopted = Atomic.make false in
  let owner =
    Domain.spawn (fun () ->
      Lwt_main.run Lwt.return_unit;
      let p, u = Lwt.wait () in
      Atomic.set handed (Some p);
      wait_for adopted;
      Lwt_main.run (Lwt.map (fun () -> Lwt.wakeup u 5) (Lwt_unix.sleep 0.02)))
  in
  let mine = Lwt_multicore.adopt (take handed) in
  Atomic.set adopted true;
  check "served by the owner's next run" (Lwt_main.run mine = 5);
  Domain.join owner

(* Canceled before the owner runs its loop, then [p] is resolved: the adoption
   stays canceled, and nothing is raised. *)
let cancel_before_the_owner_runs () =
  let handed = Atomic.make None and canceled = Atomic.make false in
  let owner =
    Domain.spawn (fun () ->
      let p, u = Lwt.wait () in
      Atomic.set handed (Some p);
      wait_for canceled;
      Lwt_main.run (Lwt.wakeup u 1; Lwt_unix.sleep 0.02))
  in
  let mine = Lwt_multicore.adopt (take handed) in
  Lwt.cancel mine;
  Atomic.set canceled true;
  Domain.join owner;
  Lwt_main.run (Lwt_unix.sleep 0.02);
  check "canceled before the owner runs, it stays canceled"
    (Lwt.state mine = Lwt.Fail Lwt.Canceled)

(* Canceled after the callback is attached, then the owner leaves and [p] is
   resolved by a [Domain.at_exit] callback: still canceled, nothing raised. *)
let cancel_then_the_owner_leaves () =
  let handed = Atomic.make None
  and adopted = Atomic.make false
  and released = Atomic.make false in
  let owner =
    Domain.spawn (fun () ->
      let p, u = Lwt.wait () in
      Domain.at_exit (fun () -> Lwt.wakeup u 1);
      let probe, probe_resolver = Lwt.wait () in
      Atomic.set handed (Some (p, probe));
      wait_for adopted;
      let rec until_released () =
        if Atomic.get released
        then Lwt.return_unit
        else Lwt.bind (Lwt_unix.sleep 0.001) until_released
      in
      Lwt_main.run
        (Lwt.wakeup probe_resolver ();
         until_released ()))
  in
  let p, probe = take handed in
  let mine = Lwt_multicore.adopt p in
  let probed = Lwt_multicore.adopt probe in
  Atomic.set adopted true;
  Lwt_main.run probed;
  Lwt.cancel mine;
  Atomic.set released true;
  Domain.join owner;
  Lwt_main.run (Lwt_unix.sleep 0.02);
  check "canceled, then its owner leaves: it stays canceled"
    (Lwt.state mine = Lwt.Fail Lwt.Canceled)

let () =
  ignore (Unix.alarm 20);
  Sys.set_signal Sys.sigalrm
    (Sys.Signal_handle
       (fun _ ->
         prerr_endline "FAILED: hung waiting for an adoption";
         Unix._exit 1));
  adopt_before_the_owner_starts ();
  owner_leaves_after_attaching ();
  owner_without_a_loop ();
  between_two_runs ();
  cancel_before_the_owner_runs ();
  cancel_then_the_owner_leaves ();
  if !failures > 0 then exit 1;
  print_endline "adopt needs no setup: ok"
