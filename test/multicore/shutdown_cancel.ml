(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Canceling [Service.stop] must not block the calling loop. Here the
   service waits for the calling loop, so joining its domain at once would
   never return. Needs other domains, hence OCaml 5. *)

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
  let main = Lwt_multicore.Loop.self () in
  (* The handler asks this loop for a value, and waits for it. *)
  let svc =
    Lwt_multicore.Service.create
      ~init:(fun () -> Lwt.return_unit)
      (fun () () ->
         let v = Lwt_multicore.Ivar.create () in
         Lwt_multicore.Loop.post main (fun () ->
           Lwt.async (fun () ->
             Lwt.map (Lwt_multicore.Ivar.resolve v) (Lwt_unix.sleep 0.3)));
         Lwt_multicore.Ivar.await v)
  in
  Lwt_main.run
    (let reply = Lwt_multicore.Service.call svc () in
     (* The handler is now waiting for this loop. *)
     Lwt.bind (Lwt_unix.sleep 0.05) (fun () ->
       let t0 = Unix.gettimeofday () in
       Lwt.bind
         (Lwt.pick [Lwt_multicore.Service.stop svc; Lwt_unix.sleep 0.05])
         (fun () ->
            check "canceling stop returns at once"
              (Unix.gettimeofday () -. t0 < 0.25);
            Lwt.bind reply (fun () -> Lwt_multicore.Service.stop svc))));
  if !failures > 0 then exit 1;
  print_endline "canceling a shutdown: ok"
