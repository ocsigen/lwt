(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A loop or a service that stops itself: its loop ends, and a later stop from
   another domain joins its domain. Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)

let within seconds p =
  Lwt.pick
    [ Lwt.map (fun x -> Some x) p
    ; Lwt.map (fun () -> None) (Lwt_unix.sleep seconds) ]

let outcome p =
  Lwt_main.run
    (within 5.
       (Lwt.catch
          (fun () -> Lwt.map (fun v -> Ok v) p)
          (fun e -> Lwt.return (Error e))))

let () =
  watchdog 30;
  let open Lwt_multicore in
  (* A spawned loop that stops itself, from work it runs. Its own [stop] is
     resolved on its domain once the loop has ended, before the domain
     retires the loop, so the call that waits for it is answered. *)
  let s = Loop.spawn () in
  check "a loop that stops itself ends, and its stop is resolved"
    (outcome (Loop.call (Loop.handle s) (fun () -> Loop.stop s)) = Some (Ok ()));
  check "a later stop from another domain joins it"
    (outcome (Loop.stop s) = Some (Ok ()));
  check "the loop is retired" (Loop.is_retired (Loop.handle s));
  (* A loop that stops itself from posted work, without waiting. *)
  let s = Loop.spawn () in
  Loop.post (Loop.handle s) (fun () -> Lwt.async (fun () -> Loop.stop s));
  check "a loop stopped by its own posted work is joined"
    (outcome (Loop.stop s) = Some (Ok ()));
  (* A service whose handler stops it: the request that does so must not wait
     for [stop], which waits for the requests in flight, its own included. *)
  let svc = ref None in
  let service =
    Service.create
      ~init:(fun () -> Lwt.return_unit)
      (fun () req ->
         if req = 0
         then
           Lwt.async (fun () ->
             match !svc with
             | Some svc -> Service.stop svc
             | None -> Lwt.return_unit);
         Lwt.return (req + 1))
  in
  svc := Some service;
  check "a request is answered" (outcome (Service.call service 1) = Some (Ok 2));
  check "the request that stops the service is answered"
    (outcome (Service.call service 0) = Some (Ok 1));
  check "the service is stopped"
    (match outcome (Service.call service 2) with
    | Some (Error Stopped) -> true
    | _ -> false);
  check "a later stop from another domain joins it"
    (outcome (Service.stop service) = Some (Ok ()));
  if !failures > 0 then exit 1;
  print_endline "self stop: ok"
