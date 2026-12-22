(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Service.create runs [init] on the domain of the service, so an Lwt value
   made there belongs to the loop that uses it. An [init] that fails leaves the
   service dead. Needs other domains, hence OCaml 5. *)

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
  (* An Lwt_mutex made by [init]: made on the caller's domain, it would
     raise Lwt.Domain_crossing in the handler. [dispose] runs on shutdown on
     the service's domain. *)
  let disposed_on = Atomic.make None in
  let svc =
    Service.create
      ~init:(fun () -> Lwt.return (Lwt_mutex.create ()))
      ~dispose:(fun m ->
        Lwt_mutex.with_lock m (fun () ->
          Atomic.set disposed_on (Some (Domain.self ()));
          Lwt.return_unit))
      (fun m x -> Lwt_mutex.with_lock m (fun () -> Lwt.return (x + 1)))
  in
  check "the handler uses a value made by init"
    (outcome (Service.call svc 1) = Ok 2);
  check "dispose has not run before shutdown" (Atomic.get disposed_on = None);
  Lwt_main.run (Service.stop svc);
  check "dispose ran on the service's domain"
    (match Atomic.get disposed_on with
    | Some d -> d <> Domain.self ()
    | None -> false);
  (* A failing dispose rejects stop without masking Stopped on later calls. *)
  let bad_dispose =
    Service.create
      ~init:(fun () -> Lwt.return_unit)
      ~dispose:(fun () -> Lwt.fail Not_found)
      (fun () x -> Lwt.return x)
  in
  check "bad_dispose answers calls normally"
    (outcome (Service.call bad_dispose 7) = Ok 7);
  check "stop rejects with dispose's exception"
    (outcome (Service.stop bad_dispose) = Error Not_found);
  check "a call after stop still gets Stopped"
    (outcome (Service.call bad_dispose 8) = Error Stopped);
  (* When init fails, dispose does not run, calls get Stopped, and stop gives
     the exception of init. *)
  let dead_disposed = Atomic.make false in
  let dead =
    Service.create
      ~init:(fun () -> Lwt.fail Exit)
      ~dispose:(fun () ->
        Atomic.set dead_disposed true;
        Lwt.return_unit)
      (fun () x -> Lwt.return x)
  in
  check "a call to a service whose init failed gets Stopped"
    (outcome (Service.call dead 1) = Error Stopped);
  check "stop gives the exception of init"
    (outcome (Service.stop dead) = Error Exit);
  check "a later call gets Stopped too"
    (outcome (Service.call dead 2) = Error Stopped);
  check "dispose does not run when init fails" (not (Atomic.get dead_disposed));
  if !failures > 0 then exit 1;
  print_endline "service init: ok"
