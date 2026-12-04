(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* An adoption whose owner's loop is retired before it attaches the callback:
   the adoption must be rejected, not stay pending forever. Needs other
   domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let () =
  ignore (Unix.alarm 20);
  (* An adoption whose owner's loop is retired before attaching the callback:
     rejected, not pending forever. *)
  let ready = Atomic.make false and go = Atomic.make false in
  let p = ref (Lwt.return 0) in
  let owner =
    Domain.spawn (fun () ->
      Lwt_main.run
        (Lwt.bind (Lwt.pause ()) (fun () ->
           ignore (Lwt_multicore.Loop.self ());
           p := fst (Lwt.wait ());
           Lwt.return_unit));
      Atomic.set ready true;
      while not (Atomic.get go) do
        Domain.cpu_relax ()
      done)
  in
  while not (Atomic.get ready) do
    Domain.cpu_relax ()
  done;
  let adopted = Lwt_multicore.adopt !p in
  Atomic.set go true;
  Domain.join owner;
  let outcome =
    Lwt_main.run
      (Lwt.catch
         (fun () -> Lwt.map (fun _ -> `Resolved) adopted)
         (function
           | Lwt_multicore.Loop_retired -> Lwt.return `Loop_retired
           | _ -> Lwt.return `Other))
  in
  check "adopting from an owner that left is rejected with Loop_retired"
    (outcome = `Loop_retired);
  if !failures > 0 then exit 1;
  print_endline "adopting from a departed owner: ok"
