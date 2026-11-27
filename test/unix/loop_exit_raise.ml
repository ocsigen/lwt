(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A callback of [Lwt_unix.at_loop_exit] that raises must not keep the other
   callbacks from running. Its exception goes to [Lwt.async_exception_hook].
   Needs other domains, hence OCaml 5. *)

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

exception Boom

let () =
  watchdog 20;
  let other_ran = Atomic.make false in
  let reported = Atomic.make false in
  (Lwt.async_exception_hook :=
     fun exn -> if exn = Boom then Atomic.set reported true);
  let d =
    Domain.spawn (fun () ->
      Lwt_main.run Lwt.return_unit;
      (* Registered last, run first. *)
      Lwt_unix.at_loop_exit (fun () -> Atomic.set other_ran true);
      Lwt_unix.at_loop_exit (fun () -> raise Boom))
  in
  Domain.join d;
  check "the other callback runs" (Atomic.get other_ran);
  check "the exception goes to the hook" (Atomic.get reported);
  if !failures > 0 then exit 1;
  print_endline "a retirement callback that raises: ok"
