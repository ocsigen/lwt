(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A loop run after its domain's loop was retired, by a [Domain.at_exit]
   callback. It cannot be reached from other domains, so waiting there must
   fail with [Loop_retired] instead of hanging. Needs other domains, hence
   OCaml 5. *)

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
  (* The domain waits for [t] in a late loop. If the wait gets as far as
     [awaiting], [t] is resolved, which posts to a closed inbox: the wake-up
     is lost, and the domain would wait forever. *)
  let t = Lwt_multicore.Ivar.create () in
  let awaiting = Atomic.make false
  and outcome = Atomic.make `None
  and self_after = Atomic.make `None in
  let d =
    Domain.spawn (fun () ->
      (* Registered before Lwt is used here, so it runs after the
         retirement. *)
      Domain.at_exit (fun () ->
        Atomic.set self_after
          (match Lwt_multicore.Loop.self () with
          | _ -> `Returned
          | exception Lwt_multicore.Loop_retired -> `Retired
          | exception _ -> `Other);
        let r =
          match
            Lwt_main.run
              (let p = Lwt_multicore.Ivar.await t in
               Atomic.set awaiting true; p)
          with
          | v -> `Value v
          | exception Lwt_multicore.Loop_retired -> `Retired
          | exception _ -> `Other
        in
        Atomic.set outcome r);
      Lwt_main.run Lwt.return_unit)
  in
  while not (Atomic.get awaiting || Atomic.get outcome <> `None) do
    Domain.cpu_relax ()
  done;
  if Atomic.get awaiting then Lwt_multicore.Ivar.resolve t 42;
  Domain.join d;
  check "Loop.self raises Loop_retired after retirement"
    (Atomic.get self_after = `Retired);
  check "waiting in a late loop fails with Loop_retired"
    (Atomic.get outcome = `Retired);
  if !failures > 0 then exit 1;
  print_endline "loops run after the retirement: ok"
