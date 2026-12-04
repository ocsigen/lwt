(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A service whose loop cannot even start: the promise of [stop] is rejected.
   The queued calls are rejected without a loop: a second loop would fail the
   same way, and [stop] would wait forever. Needs other domains, hence
   OCaml 5. *)

[@@@alert "-trespassing"]

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. A handler would not run while the
   main domain is blocked in [Domain.join]. *)
let watchdog seconds = ignore (Unix.alarm seconds)

exception No_loop

let () =
  watchdog 20;
  (* Makes every loop of a spawned domain fail as it starts. *)
  Lwt_main.on_loop_start (fun () ->
    if not (Domain.is_main_domain ()) then raise No_loop);
  let svc =
    Lwt_multicore.Service.create
      ~init:(fun () -> Lwt.return_unit)
      (fun () x -> Lwt.return x)
  in
  let outcome p =
    Lwt.catch
      (fun () -> Lwt.map (fun _ -> `Done) p)
      (function
        | No_loop -> Lwt.return `No_loop
        | Lwt_multicore.Stopped -> Lwt.return `Stopped
        | _ -> Lwt.return `Other)
  in
  let call, stop =
    Lwt_main.run
      (Lwt.bind
         (outcome (Lwt_multicore.Service.call svc 1))
         (fun call ->
            Lwt.map
              (fun stop -> call, stop)
              (outcome (Lwt_multicore.Service.stop svc))))
  in
  (* The argument of [Lwt_main.run] is evaluated before the loop starts, so
     the service may answer a call that is already queued. *)
  check "the call is answered or rejected" (call <> `Other);
  check "shutdown is rejected with the exception" (stop = `No_loop);
  if !failures > 0 then exit 1;
  print_endline "a service without a loop: ok"
